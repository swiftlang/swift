//===--- DeclSynthesizer.cpp - Synthesize helper Swift decls --------------===//
//
// This source file is part of the Swift.org open source project
//
// Copyright (c) 2014 - 2022 Apple Inc. and the Swift project authors
// Licensed under Apache License v2.0 with Runtime Library Exception
//
// See https://swift.org/LICENSE.txt for license information
// See https://swift.org/CONTRIBUTORS.txt for the list of Swift project authors
//
//===----------------------------------------------------------------------===//

#include "SwiftDeclSynthesizer.h"
#include "CXXMethodBridging.h"
#include "swift/AST/ASTAllocated.h"
#include "swift/AST/ASTMangler.h"
#include "swift/AST/Attr.h"
#include "swift/AST/AttrKind.h"
#include "swift/AST/Builtins.h"
#include "swift/AST/Decl.h"
#include "swift/AST/DiagnosticsClangImporter.h"
#include "swift/AST/Expr.h"
#include "swift/AST/ParameterList.h"
#include "swift/AST/Pattern.h"
#include "swift/AST/PrettyStackTrace.h"
#include "swift/AST/Stmt.h"
#include "swift/AST/TypeCheckRequests.h"
#include "swift/Basic/Assertions.h"
#include "swift/Basic/SourceLoc.h"
#include "swift/ClangImporter/ClangImporterRequests.h"
#include "ClangSynthesizedDecls.h"
#include "clang/AST/ASTContext.h"
#include "clang/AST/Attrs.inc"
#include "clang/AST/DeclCXX.h"
#include "clang/AST/DeclarationName.h"
#include "clang/AST/Expr.h"
#include "clang/AST/ExprCXX.h"
#include "clang/AST/Mangle.h"
#include "clang/AST/OperationKinds.h"
#include "clang/AST/Stmt.h"
#include "clang/AST/Type.h"
#include "clang/Basic/LangOptions.h"
#include "clang/Basic/SourceLocation.h"
#include "clang/Basic/Specifiers.h"
#include "clang/Sema/DelayedDiagnostic.h"
#include "clang/Sema/DynamicAllocationArgumentsCXX.h"
#include "clang/Sema/EnterExpressionEvaluationContext.h"
#include "clang/Sema/Sema.h"
#include "llvm/ADT/STLExtras.h"
#include "llvm/ADT/Twine.h"
#include "llvm/Support/TrailingObjects.h"

using namespace swift;
using namespace importer;

ParamDecl *importer::createNewValueParam(ASTContext &ctx, Type type,
                                         DeclContext *dc) {
  auto *param =
      new (ctx) ParamDecl(SourceLoc(), SourceLoc(), Identifier(), SourceLoc(),
                          ctx.getIdentifier("newValue"), dc);
  param->setSpecifier(ParamSpecifier::Default);
  param->setInterfaceType(type);
  return param;
}

/// Build forwarding argument expressions for a set of clang parameters.
/// Parameters with rvalue reference types or move-only value types are wrapped
/// in a static_cast to preserve move semantics.
static SmallVector<clang::Expr *> buildClangForwardingArgs(
    clang::ASTContext &clangCtx, clang::Sema &clangSema,
    ArrayRef<clang::ParmVarDecl *> params,
    ClangImporter::Implementation &impl) {
  SmallVector<clang::Expr *> args;
  args.reserve(params.size());
  for (auto *param : params) {
    auto type = param->getType();
    clang::Expr *argExpr = createClangDeclRefExpr(
        clangCtx, param, type.getNonReferenceType(), clang::VK_LValue);
    bool isMoveOnly =
        !type->isReferenceType() &&
        getCxxValueSemanticsKind(type.getTypePtr(), impl) ==
            CxxValueSemanticsKind::MoveOnly;
    if (type->isRValueReferenceType() || isMoveOnly) {
      argExpr = clangSema
                    .BuildCXXNamedCast(
                        clang::SourceLocation(), clang::tok::kw_static_cast,
                        clangCtx.getTrivialTypeSourceInfo(
                            isMoveOnly ? clangCtx.getRValueReferenceType(type)
                                       : type),
                        argExpr, clang::SourceRange(), clang::SourceRange())
                    .get();
    }
    args.push_back(argExpr);
  }
  return args;
}

static std::pair<BraceStmt *, bool>
createSingleReturnBody(ASTContext &ctx, Expr *expr,
                       bool isTypeChecked = true) {
  auto *ret = ReturnStmt::createImplicit(ctx, expr);
  auto *body = BraceStmt::create(ctx, SourceLoc(), ASTNode(ret), SourceLoc(),
                                 /*implicit*/ true);
  return {body, isTypeChecked};
}

static Argument createSelfArg(AccessorDecl *accessorDecl) {
  ASTContext &ctx = accessorDecl->getASTContext();

  auto selfDecl = accessorDecl->getImplicitSelfDecl();
  auto selfRefExpr = new (ctx) DeclRefExpr(selfDecl, DeclNameLoc(),
                                           /*implicit*/ true);

  if (!accessorDecl->isMutating()) {
    selfRefExpr->setType(selfDecl->getInterfaceType());
    return Argument::unlabeled(selfRefExpr);
  }
  selfRefExpr->setType(LValueType::get(selfDecl->getInterfaceType()));
  return Argument::implicitInOut(ctx, selfRefExpr);
}

static CallExpr *createAccessorImplCallExpr(FuncDecl *accessorImpl,
                                            Argument selfArg,
                                            ArrayRef<Expr *> keyRefExprs) {
  ASTContext &ctx = accessorImpl->getASTContext();

  auto accessorImplExpr =
      new (ctx) DeclRefExpr(ConcreteDeclRef(accessorImpl), DeclNameLoc(),
                            /*Implicit*/ true);
  accessorImplExpr->setType(accessorImpl->getInterfaceType());

  auto accessorImplDotCallExpr =
      DotSyntaxCallExpr::create(ctx, accessorImplExpr, SourceLoc(), selfArg);
  accessorImplDotCallExpr->setType(accessorImpl->getMethodInterfaceType());
  accessorImplDotCallExpr->setThrows(nullptr);

  ArgumentList *argList = ArgumentList::forImplicitUnlabeled(ctx, keyRefExprs);

  auto *accessorImplCallExpr =
      CallExpr::createImplicit(ctx, accessorImplDotCallExpr, argList);
  accessorImplCallExpr->setType(accessorImpl->getResultInterfaceType());
  accessorImplCallExpr->setThrows(nullptr);
  return accessorImplCallExpr;
}

static DeclRefExpr *createParamRefExpr(AbstractFunctionDecl *accessorDecl,
                                       unsigned index) {
  ASTContext &ctx = accessorDecl->getASTContext();

  auto paramDecl = accessorDecl->getParameters()->get(index);
  auto paramRefExpr = new (ctx) DeclRefExpr(paramDecl, DeclNameLoc(),
                                            /*Implicit*/ true);
  paramRefExpr->setType(paramDecl->getTypeInContext());
  return paramRefExpr;
}

static SmallVector<Expr *>
createForwardingParamRefExprs(AbstractFunctionDecl *funcDecl,
                              unsigned startIdx = 0) {
  SmallVector<Expr *> result;
  auto count = funcDecl->getParameters()->size();
  result.reserve(count - startIdx);
  for (size_t idx = startIdx; idx < count; ++idx)
    result.push_back(createParamRefExpr(funcDecl, idx));
  return result;
}

static AccessorDecl *makeFieldGetterDecl(ClangImporter::Implementation &Impl,
                                         DeclContext *dc,
                                         VarDecl *importedFieldDecl,
                                         ClangNode clangNode = ClangNode()) {
  auto &C = Impl.SwiftContext;

  auto *params = ParameterList::createEmpty(C);

  auto getterType = importedFieldDecl->getInterfaceType();
  auto getterDecl = AccessorDecl::create(
      C,
      /*declLoc=*/importedFieldDecl->getLoc(),
      /*AccessorKeywordLoc=*/SourceLoc(), AccessorKind::Get, importedFieldDecl,
      /*Async=*/false, /*AsyncLoc=*/SourceLoc(),
      /*Throws=*/false,
      /*ThrowsLoc=*/SourceLoc(), /*ThrownType=*/TypeLoc(),
      params, getterType, dc, clangNode);
  getterDecl->setAccess(importedFieldDecl->getFormalAccess());
  getterDecl->setIsObjC(false);
  getterDecl->setIsDynamic(false);

  return getterDecl;
}

static AccessorDecl *makeFieldSetterDecl(ClangImporter::Implementation &Impl,
                                         DeclContext *dc,
                                         VarDecl *importedFieldDecl,
                                         ClangNode clangNode = ClangNode()) {
  auto &C = Impl.SwiftContext;
  auto newValueDecl = new (C) ParamDecl(SourceLoc(), SourceLoc(), Identifier(),
                                        SourceLoc(), C.Id_value, dc);
  newValueDecl->setSpecifier(ParamSpecifier::Default);
  newValueDecl->setInterfaceType(importedFieldDecl->getInterfaceType());

  auto *params = ParameterList::createWithoutLoc(newValueDecl);

  auto voidTy = TupleType::getEmpty(C);

  auto setterDecl = AccessorDecl::create(
      C,
      /*declLoc=*/SourceLoc(),
      /*AccessorKeywordLoc=*/SourceLoc(), AccessorKind::Set, importedFieldDecl,
      /*Async=*/false, /*AsyncLoc=*/SourceLoc(),
      /*Throws=*/false,
      /*ThrowsLoc=*/SourceLoc(), /*ThrownType=*/TypeLoc(),
      params, voidTy, dc, clangNode);
  setterDecl->setIsObjC(false);
  setterDecl->setIsDynamic(false);
  if (!isa<ClassDecl>(dc) && !importedFieldDecl->isStatic())
    setterDecl->setSelfAccessKind(SelfAccessKind::Mutating);
  setterDecl->setAccess(importedFieldDecl->getSetterFormalAccess());

  return setterDecl;
}

std::pair<VarDecl *, PatternBindingDecl *>
SwiftDeclSynthesizer::createVarWithPattern(DeclContext *dc, Identifier name,
                                           Type ty,
                                           VarDecl::Introducer introducer,
                                           bool isImplicit, AccessLevel access,
                                           AccessLevel setterAccess) {
  ASTContext &ctx = dc->getASTContext();

  // Create a variable to store the underlying value.
  auto var = new (ctx) VarDecl(
      /*IsStatic*/ false, introducer, SourceLoc(), name, dc);
  if (isImplicit)
    var->setImplicit();
  var->setInterfaceType(ty);
  var->setAccess(access);
  var->setSetterAccess(setterAccess);

  // Create a pattern binding to describe the variable.
  Pattern *varPattern = createTypedNamedPattern(var);
  auto *patternBinding = PatternBindingDecl::create(
      ctx, /*StaticLoc*/ SourceLoc(), StaticSpellingKind::None,
      /*VarLoc*/ SourceLoc(), varPattern, /*EqualLoc*/ SourceLoc(),
      /*InitExpr*/ nullptr, dc);
  if (isImplicit)
    patternBinding->setImplicit();

  return {var, patternBinding};
}

Pattern *SwiftDeclSynthesizer::createTypedNamedPattern(VarDecl *decl) {
  ASTContext &Ctx = decl->getASTContext();
  Type ty = decl->getTypeInContext();

  Pattern *P = new (Ctx) NamedPattern(decl);
  P->setType(ty);
  P->setImplicit();
  return TypedPattern::createImplicit(Ctx, P, ty);
}

namespace {
using ConstantGetterBodyContextData =
    llvm::PointerIntPair<Expr *, 2, ConstantConvertKind>;
} // namespace

Type SwiftDeclSynthesizer::getConstantLiteralType(
    Type type, ConstantConvertKind convertKind) {
  switch (convertKind) {
  case ConstantConvertKind::Construction:
  case ConstantConvertKind::ConstructionWithUnwrap: {
    auto found = ImporterImpl.RawTypes.find(type->getAnyNominal());
    assert(found != ImporterImpl.RawTypes.end());
    return found->second;
  }

  default:
    return type;
  }
}

// This method is exposed on SwiftDeclSynthesizer to keep code that accesses
// RawTypes together.
bool SwiftDeclSynthesizer::isCGFloat(Type type) {
  auto found = ImporterImpl.RawTypes.find(type->getAnyNominal());
  return found != ImporterImpl.RawTypes.end() && found->second->isCGFloat();
}

// This method is exposed on SwiftDeclSynthesizer to keep code that accesses
// RawTypes together.
bool SwiftDeclSynthesizer::isObjCBool(Type type) {
  auto found = ImporterImpl.RawTypes.find(type->getAnyNominal());
  return found != ImporterImpl.RawTypes.end() && found->second->isObjCBool();
}

bool SwiftDeclSynthesizer::isUnicodeScalar(Type type) {
  auto found = ImporterImpl.RawTypes.find(type->getAnyNominal());
  return found != ImporterImpl.RawTypes.end() &&
         found->second->isUnicodeScalar();
}

VarDecl *SwiftDeclSynthesizer::createConstant(Identifier name,
                                              DeclContext *dc, Type type,
                                              const clang::APValue &value,
                                              ConstantConvertKind convertKind,
                                              bool isStatic, ClangNode ClangN,
                                              AccessLevel access) {
  // Create the integer literal value.
  Expr *expr = nullptr;
  switch (value.getKind()) {
  case clang::APValue::AddrLabelDiff:
  case clang::APValue::Array:
  case clang::APValue::ComplexFloat:
  case clang::APValue::ComplexInt:
  case clang::APValue::FixedPoint:
  case clang::APValue::Indeterminate:
  case clang::APValue::LValue:
  case clang::APValue::MemberPointer:
  case clang::APValue::None:
  case clang::APValue::Struct:
  case clang::APValue::Union:
  case clang::APValue::Vector:
  case clang::APValue::Reflection:
  case clang::APValue::Matrix:
    llvm_unreachable("Unhandled APValue kind");

  case clang::APValue::Float:
  case clang::APValue::Int: {
    auto &context = ImporterImpl.SwiftContext;
    // Print the value.
    llvm::SmallString<16> printedValueBuf;
    if (value.getKind() == clang::APValue::Int) {
      value.getInt().toString(printedValueBuf);
    } else {
      assert(value.getFloat().isFinite() && "can't handle infinities or NaNs");
      value.getFloat().toString(printedValueBuf);
    }
    StringRef printedValue = printedValueBuf.str();

    // If this was a negative number, record that and strip off the '-'.
    bool isNegative = printedValue.front() == '-';
    if (isNegative)
      printedValue = printedValue.drop_front();

    auto literalType = getConstantLiteralType(type, convertKind);

    // Create the expression node.
    StringRef printedValueCopy(context.AllocateCopy(printedValue));
    if (value.getKind() == clang::APValue::Int) {
      // Check if "type" is Bool or a C++ enum with an underlying type of Bool.
      // NOTE: This must match the condition in `importNumericLiteral`.
      if (isBoolOrBoolEnumType(type)) {
        auto *boolExpr = new (context)
            BooleanLiteralExpr(value.getInt().getBoolValue(), SourceLoc(),
                               /*Implicit=*/true);

        boolExpr->setBuiltinInitializer(context.getBoolBuiltinInitDecl());
        boolExpr->setType(literalType);

        expr = boolExpr;
      } else {
        auto *intExpr =
            new (context) IntegerLiteralExpr(printedValueCopy, SourceLoc(),
                                             /*Implicit=*/true);

        auto *intDecl = literalType->getAnyNominal();
        intExpr->setBuiltinInitializer(context.getIntBuiltinInitDecl(intDecl));
        intExpr->setType(literalType);

        expr = intExpr;
      }
    } else {
      auto *floatExpr =
          new (context) FloatLiteralExpr(printedValueCopy, SourceLoc(),
                                         /*Implicit=*/true);

      auto maxFloatTypeDecl = context.get_MaxBuiltinFloatTypeDecl();
      floatExpr->setBuiltinType(maxFloatTypeDecl->getUnderlyingType());

      auto *floatDecl = literalType->getAnyNominal();
      floatExpr->setBuiltinInitializer(
          context.getFloatBuiltinInitDecl(floatDecl));
      floatExpr->setType(literalType);

      expr = floatExpr;
    }

    if (isNegative)
      cast<NumberLiteralExpr>(expr)->setNegative(SourceLoc());

    break;
  }
  }

  assert(expr);
  return createConstant(name, dc, type, expr, convertKind, isStatic, ClangN,
                        access);
}

VarDecl *SwiftDeclSynthesizer::createConstant(Identifier name,
                                              DeclContext *dc, Type type,
                                              StringRef value,
                                              ConstantConvertKind convertKind,
                                              bool isStatic, ClangNode ClangN,
                                              AccessLevel access) {
  ASTContext &ctx = ImporterImpl.SwiftContext;

  auto expr = new (ctx) StringLiteralExpr(value, SourceRange());

  auto literalType = getConstantLiteralType(type, convertKind);
  auto *stringDecl = literalType->getAnyNominal();
  expr->setBuiltinInitializer(ctx.getStringBuiltinInitDecl(stringDecl));
  expr->setType(literalType);

  return createConstant(name, dc, type, expr, convertKind, isStatic, ClangN,
                        access);
}

/// Synthesizer callback to synthesize the getter for a constant value.
static std::pair<BraceStmt *, bool>
synthesizeConstantGetterBody(AbstractFunctionDecl *afd, void *voidContext) {
  ASTContext &ctx = afd->getASTContext();
  auto func = cast<AccessorDecl>(afd);
  VarDecl *constantVar = cast<VarDecl>(func->getStorage());
  Type type = func->mapTypeIntoEnvironment(constantVar->getValueInterfaceType());

  auto contextData =
      ConstantGetterBodyContextData::getFromOpaqueValue(voidContext);
  Expr *expr = contextData.getPointer();
  ConstantConvertKind convertKind = contextData.getInt();

  // If we need a conversion, add one now.
  switch (convertKind) {
  case ConstantConvertKind::None:
    break;

  case ConstantConvertKind::Construction:
  case ConstantConvertKind::ConstructionWithUnwrap: {
    auto typeRef = TypeExpr::createImplicit(type, ctx);

    // Reference init(rawValue: T)
    ConstructorDecl *init = nullptr;
    DeclName initName =
        DeclName(ctx, DeclBaseName::createConstructor(), {ctx.Id_rawValue});
    auto nominal = type->getAnyNominal();
    for (auto found : nominal->lookupDirect(initName)) {
      init = dyn_cast<ConstructorDecl>(found);
      if (init && init->getDeclContext() == nominal)
        break;
    }
    assert(init && "did not find init(rawValue:)");

    auto initTy = init->getInterfaceType()->removeArgumentLabels(1);
    auto declRef = new (ctx) DeclRefExpr(init, DeclNameLoc(), /*Implicit=*/true,
                                         AccessSemantics::Ordinary, initTy);

    // (Self) -> ...
    initTy = initTy->castTo<FunctionType>()->getResult();
    auto initRef = DotSyntaxCallExpr::create(
        ctx, declRef, SourceLoc(), Argument::unlabeled(typeRef), initTy);
    initRef->setThrows(nullptr);

    // (rawValue: T) -> ...
    initTy = initTy->castTo<FunctionType>()->getResult();

    auto *argList = ArgumentList::forImplicitSingle(ctx, ctx.Id_rawValue, expr);
    auto initCall = CallExpr::createImplicit(ctx, initRef, argList);
    initCall->setType(initTy);
    initCall->setThrows(nullptr);

    expr = initCall;

    // Force unwrap if our init(rawValue:) is failable, which is currently
    // the case with enums.
    if (convertKind == ConstantConvertKind::ConstructionWithUnwrap) {
      initTy = initTy->getOptionalObjectType();
      expr = new (ctx) ForceValueExpr(expr, SourceLoc());
      expr->setType(initTy);
    }

    assert(initTy->isEqual(type));
    break;
  }
  }

  return createSingleReturnBody(ctx, expr);
}

VarDecl *SwiftDeclSynthesizer::createConstant(Identifier name,
                                              DeclContext *dc, Type type,
                                              Expr *valueExpr,
                                              ConstantConvertKind convertKind,
                                              bool isStatic, ClangNode ClangN,
                                              AccessLevel access) {
  auto &C = ImporterImpl.SwiftContext;

  VarDecl *var = nullptr;
  if (ClangN) {
    var = ImporterImpl.createDeclWithClangNode<VarDecl>(
        ClangN, access,
        /*IsStatic*/ isStatic, VarDecl::Introducer::Var, SourceLoc(), name, dc);
  } else {
    var = new (C) VarDecl(
        /*IsStatic*/ isStatic, VarDecl::Introducer::Var, SourceLoc(), name, dc);
  }

  var->setInterfaceType(type);
  var->setIsObjC(false);
  var->setIsDynamic(false);

  auto *params = ParameterList::createEmpty(C);

  // Create the getter function declaration.
  auto func = AccessorDecl::create(
      C,
      /*declLoc=*/SourceLoc(),
      /*AccessorKeywordLoc=*/SourceLoc(), AccessorKind::Get, var,
      /*Async=*/false, /*AsyncLoc=*/SourceLoc(),
      /*Throws=*/false,
      /*ThrowsLoc=*/SourceLoc(), /*ThrownType=*/TypeLoc(),
      params, type, dc);
  func->setStatic(isStatic);
  func->setIsObjC(false);
  func->setIsDynamic(false);

  func->setBodySynthesizer(
      synthesizeConstantGetterBody,
      ConstantGetterBodyContextData(valueExpr, convertKind).getOpaqueValue());

  // Mark the function transparent so that we inline it away completely.
  func->addAttribute(new (C) TransparentAttr(/*implicit*/ true));
  var->addAttribute(NonisolatedAttr::createImplicit(C));

  // Set the function up as the getter.
  ClangImporter::Implementation::makeComputed(var, func, nullptr);

  return var;
}

// MARK: Struct default initializers

/// Synthesize a statement that assigns `Builtin.zeroInitializer()` to self,
/// zero-filling all of its storage.
static ASTNode createZeroInitializeSelfStmt(ConstructorDecl *constructor) {
  ASTContext &ctx = constructor->getASTContext();

  // Construct the left-hand reference to self.
  auto *selfDecl = constructor->getImplicitSelfDecl();
  Expr *lhs = new (ctx) DeclRefExpr(selfDecl, DeclNameLoc(), /*Implicit=*/true);
  auto selfType = selfDecl->getTypeInContext();
  lhs->setType(LValueType::get(selfType));

  // Construct the call to Builtin.zeroInitializer.
  auto zeroInitializerFunc =
      cast<FuncDecl>(getBuiltinValueDecl(ctx, "zeroInitializer"));
  SubstitutionMap subMap = SubstitutionMap::get(
      zeroInitializerFunc->getGenericSignature(), llvm::ArrayRef(selfType),
      LookUpConformanceInModule());
  ConcreteDeclRef concreteDeclRef(zeroInitializerFunc, subMap);
  auto zeroInitializerRef =
      new (ctx) DeclRefExpr(concreteDeclRef, DeclNameLoc(), /*implicit*/ true);
  // FIXME: Verify ExtInfo state is correct, not working by accident.
  FunctionType::ExtInfo info;
  zeroInitializerRef->setType(FunctionType::get({}, {}, selfType, info));

  auto call = CallExpr::createImplicitEmpty(ctx, zeroInitializerRef);
  call->setType(selfType);
  call->setThrows(nullptr);

  auto assign = new (ctx) AssignExpr(lhs, SourceLoc(), call, /*implicit*/ true);
  assign->setType(TupleType::getEmpty(ctx));
  return assign;
}

/// Synthesize the body for an struct default initializer.
static std::pair<BraceStmt *, bool>
synthesizeStructDefaultConstructorBody(AbstractFunctionDecl *afd,
                                       void *context) {
  auto constructor = cast<ConstructorDecl>(afd);
  ASTContext &ctx = constructor->getASTContext();

  auto assign = createZeroInitializeSelfStmt(constructor);
  auto *ret = ReturnStmt::createImplicit(ctx, /*expr*/ nullptr);

  // Create the function body.
  auto body = BraceStmt::create(ctx, SourceLoc(), {assign, ret}, SourceLoc());
  return {body, /*isTypeChecked*/ true};
}

ConstructorDecl *
SwiftDeclSynthesizer::createDefaultConstructor(NominalTypeDecl *structDecl) {
  auto &context = ImporterImpl.SwiftContext;

  auto emptyPL = ParameterList::createEmpty(context);

  // Create the constructor.
  DeclName name(context, DeclBaseName::createConstructor(), emptyPL);
  auto constructor = new (context)
      ConstructorDecl(name, structDecl->getLoc(),
                      /*Failable=*/false, /*FailabilityLoc=*/SourceLoc(),
                      /*Async=*/false, /*AsyncLoc=*/SourceLoc(),
                      /*Throws=*/false, /*ThrowsLoc=*/SourceLoc(),
                      /*ThrownType=*/TypeLoc(), emptyPL,
                      /*GenericParams=*/nullptr, structDecl);

  constructor->copyFormalAccessFrom(structDecl);

  // Mark the constructor transparent so that we inline it away completely.
  constructor->addAttribute(new (context) TransparentAttr(/*implicit*/ true));

  constructor->setBodySynthesizer(synthesizeStructDefaultConstructorBody);

  // We're done.
  return constructor;
}

// MARK: Struct value initializers

/// Context blob for \c synthesizeValueConstructorBody , with the
/// constructor's members stored as a trailing array.
class ValueConstructorBodyContext final
    : public ASTAllocated<ValueConstructorBodyContext>,
      private llvm::TrailingObjects<ValueConstructorBodyContext, VarDecl *> {
  friend TrailingObjects;

  size_t ShouldZeroInit : 1;
  size_t NumMembers : std::numeric_limits<size_t>::digits - 1;

  ValueConstructorBodyContext(ArrayRef<VarDecl *> members, bool shouldZeroInit)
      : ShouldZeroInit(shouldZeroInit), NumMembers(members.size()) {
    std::uninitialized_copy(members.begin(), members.end(),
                            getTrailingObjects());
  }

  size_t numTrailingObjects(OverloadToken<VarDecl *>) const {
    return NumMembers;
  }

public:
  static ValueConstructorBodyContext *
  create(ASTContext &ctx, ArrayRef<VarDecl *> members, bool shouldZeroInit) {
    auto size = totalSizeToAlloc<VarDecl *>(members.size());
    auto mem = ctx.Allocate(size, alignof(ValueConstructorBodyContext));
    return ::new (mem) ValueConstructorBodyContext(members, shouldZeroInit);
  }

  bool shouldZeroInit() const { return ShouldZeroInit; }

  ArrayRef<VarDecl *> getMembers() const {
    return {getTrailingObjects(), NumMembers};
  }
};

/// Synthesizer callback for the body of a struct value constructor.
static std::pair<BraceStmt *, bool>
synthesizeValueConstructorBody(AbstractFunctionDecl *afd, void *context) {
  auto constructor = cast<ConstructorDecl>(afd);
  auto *bodyContext = static_cast<ValueConstructorBodyContext *>(context);

  ASTContext &ctx = constructor->getASTContext();

  // Assign all of the member variables appropriately.
  SmallVector<ASTNode, 4> stmts;

  auto *selfDecl = constructor->getImplicitSelfDecl();

  if (bodyContext->shouldZeroInit())
    stmts.push_back(createZeroInitializeSelfStmt(constructor));

  // To keep DI happy, initialize stored properties before computed.
  for (unsigned pass = 0; pass < 2; ++pass) {
    unsigned paramPos = 0;

    for (auto var : bodyContext->getMembers()) {

      if (isa_and_nonnull<clang::IndirectFieldDecl>(var->getClangDecl()))
        continue;

      // Peephole through a computed C array projection to its stored
      // counterpart if it has one. Avoids needing ugly DI hacks.
      bool reinterpretToTarget = false;
      if (!var->hasStorage()) {
        if (auto *counterpart = dyn_cast_or_null<VarDecl>(
                importer::getDeclForCounterpartCArrayProjection(var))) {
          if (counterpart->hasStorage()) {
            var = counterpart;
            reinterpretToTarget = true;
          }
        }
      }

      if (var->hasStorage() == (pass != 0)) {
        ++paramPos;
        continue;
      }

      // Construct left-hand side.
      Expr *lhs = new (ctx) DeclRefExpr(selfDecl, DeclNameLoc(),
                                        /*Implicit=*/true);
      lhs->setType(LValueType::get(selfDecl->getTypeInContext()));

      auto semantics = (var->hasStorage() ? AccessSemantics::DirectToStorage
                                          : AccessSemantics::Ordinary);

      lhs = new (ctx) MemberRefExpr(lhs, SourceLoc(), var, DeclNameLoc(),
                                    /*Implicit=*/true, semantics);
      lhs->setType(LValueType::get(var->getTypeInContext()));

      // Construct right-hand side.
      Expr *rhs = createParamRefExpr(constructor, paramPos);
      if (reinterpretToTarget)
        rhs = SwiftDeclSynthesizer::synthesizeReturnReinterpretCast(
            ctx, rhs->getType(), var->getTypeInContext(), rhs);

      // Add assignment.
      auto assign = new (ctx) AssignExpr(lhs, SourceLoc(), rhs,
                                         /*Implicit=*/true);
      assign->setType(TupleType::getEmpty(ctx));

      stmts.push_back(assign);
      ++paramPos;
    }
  }

  stmts.push_back(ReturnStmt::createImplicit(ctx, /*expr*/ nullptr));

  // Create the function body.
  auto body = BraceStmt::create(ctx, SourceLoc(), stmts, SourceLoc());
  return {body, /*isTypeChecked=*/true};
}

ConstructorDecl *SwiftDeclSynthesizer::createValueConstructor(
    NominalTypeDecl *structDecl, ArrayRef<VarDecl *> members,
    ValueConstructorOptions options,
    AccessLevel maxAccess) {
  auto &context = ImporterImpl.SwiftContext;
  bool wantCtorParamNames =
      options.contains(ValueConstructorFlags::WantParamNames);

  // Construct the set of parameters from the list of members.
  SmallVector<ParamDecl *, 8> valueParameters;
  for (auto var : members) {
    if (var->isStatic())
      continue;

    bool generateParamName = wantCtorParamNames;

    if (var->hasClangNode()) {
      // TODO create value constructor with indirect fields instead of the
      // generated __Anonymous_field.
      if (isa<clang::IndirectFieldDecl>(var->getClangDecl()))
        continue;

      if (auto clangField = dyn_cast<clang::FieldDecl>(var->getClangDecl()))
        if (clangField->isAnonymousStructOrUnion() ||
            clangField->getDeclName().isEmpty())
          generateParamName = false;
    }

    Identifier argName = generateParamName ? var->getName() : Identifier();
    auto param =
        new (context) ParamDecl(SourceLoc(), SourceLoc(), argName, SourceLoc(),
                                var->getName(), structDecl);
    param->setSpecifier(ParamSpecifier::Default);
    param->setInterfaceType(var->getInterfaceType());
    ClangImporter::Implementation::recordImplicitUnwrapForDecl(
        param, var->isImplicitlyUnwrappedOptional());

    // Don't allow the parameter to accept temporary pointer conversions.
    param->setNonEphemeralIfPossible();

    valueParameters.push_back(param);
  }

  auto *paramList = ParameterList::create(context, valueParameters);

  // Create the constructor
  DeclName name(context, DeclBaseName::createConstructor(), paramList);
  auto constructor = new (context)
      ConstructorDecl(name, structDecl->getLoc(),
                      /*Failable=*/false, /*FailabilityLoc=*/SourceLoc(),
                      /*Async=*/false, /*AsyncLoc=*/SourceLoc(),
                      /*Throws=*/false, /*ThrowsLoc=*/SourceLoc(),
                      /*ThrownType=*/TypeLoc(), paramList,
                      /*GenericParams=*/nullptr, structDecl);

  constructor->copyFormalAccessFrom(structDecl);
  if (constructor->getFormalAccess() > maxAccess)
    constructor->overwriteAccess(maxAccess);

  // Make the constructor transparent so we inline it away completely.
  constructor->addAttribute(new (context) TransparentAttr(/*implicit*/ true));

  assert((!options.contains(ValueConstructorFlags::WantZeroInitPrologue) ||
          options.contains(ValueConstructorFlags::WantBody)) &&
         "zero-init prologue requires a synthesized body");
  if (options.contains(ValueConstructorFlags::WantBody)) {
    auto *bodyContext = ValueConstructorBodyContext::create(
        context, members,
        options.contains(ValueConstructorFlags::WantZeroInitPrologue));
    constructor->setBodySynthesizer(synthesizeValueConstructorBody,
                                    bodyContext);
  }

  // We're done.
  return constructor;
}

// MARK: Struct RawValue initializers

/// Synthesizer callback for a raw value bridging constructor body.
static std::pair<BraceStmt *, bool>
synthesizeRawValueBridgingConstructorBody(AbstractFunctionDecl *afd,
                                          void *context) {
  auto init = cast<ConstructorDecl>(afd);
  VarDecl *storedRawValue = static_cast<VarDecl *>(context);

  ASTContext &ctx = init->getASTContext();

  auto selfDecl = init->getImplicitSelfDecl();
  auto storedType = storedRawValue->getInterfaceType();

  // Construct left-hand side.
  Expr *lhs = new (ctx) DeclRefExpr(selfDecl, DeclNameLoc(),
                                    /*Implicit=*/true);
  lhs->setType(LValueType::get(selfDecl->getTypeInContext()));

  lhs = new (ctx)
      MemberRefExpr(lhs, SourceLoc(), storedRawValue, DeclNameLoc(),
                    /*Implicit=*/true, AccessSemantics::DirectToStorage);
  lhs->setType(LValueType::get(storedType));

  // Construct right-hand side.
  // FIXME: get the parameter from the init, and plug it in here.
  auto *paramDecl = init->getParameters()->get(0);
  auto *paramRef = createParamRefExpr(init, 0);

  Expr *rhs = paramRef;
  if (!storedRawValue->getInterfaceType()->isEqual(paramDecl->getInterfaceType())) {
    auto bridge = new (ctx) BridgeToObjCExpr(paramRef, storedType);
    bridge->setType(storedType);

    rhs = CoerceExpr::createImplicit(ctx, bridge, storedType);
  }

  // Add assignment.
  auto assign = new (ctx) AssignExpr(lhs, SourceLoc(), rhs,
                                     /*Implicit=*/true);
  assign->setType(TupleType::getEmpty(ctx));

  auto *ret = ReturnStmt::createImplicit(ctx, /*expr*/ nullptr);

  auto body = BraceStmt::create(ctx, SourceLoc(), {assign, ret}, SourceLoc());
  return {body, /*isTypeChecked=*/true};
}

ConstructorDecl *SwiftDeclSynthesizer::createRawValueBridgingConstructor(
    StructDecl *structDecl, VarDecl *computedRawValue, VarDecl *storedRawValue,
    ValueConstructorOptions options) {
  auto init = createValueConstructor(structDecl, computedRawValue,
                                     options - ValueConstructorFlags::WantBody);
  // Insert our custom init body
  if (options.contains(ValueConstructorFlags::WantBody)) {
    init->setBodySynthesizer(synthesizeRawValueBridgingConstructorBody,
                             storedRawValue);
  }

  return init;
}

static std::pair<BraceStmt *, bool>
synthesizeAsReferenceBody(AbstractFunctionDecl *afd, void *context) {
  auto getterDecl = cast<AccessorDecl>(afd);
  auto getterImpl = static_cast<FuncDecl *>(context);

  ASTContext &ctx = getterDecl->getASTContext();

  auto selfArg = createSelfArg(getterDecl);
  auto *getterImplCallExpr =
      createAccessorImplCallExpr(getterImpl, selfArg, {});

  return createSingleReturnBody(ctx, getterImplCallExpr);
}

VarDecl *SwiftDeclSynthesizer::createSmartPtrBridgingProperty(
    FuncDecl *bridgingFunction) {
  auto smartPtrType = bridgingFunction->getDeclContext();
  auto referenceType = bridgingFunction->getResultInterfaceType();
  auto result = new (ImporterImpl.SwiftContext) VarDecl(
      /*isStatic*/ false, VarDecl::Introducer::Var,
      bridgingFunction->getStartLoc(),
      ImporterImpl.SwiftContext.getIdentifier("asReference"), smartPtrType);
  result->setInterfaceType(referenceType);
  result->copyFormalAccessFrom(bridgingFunction);

  AccessorDecl *getterDecl = AccessorDecl::create(
      ImporterImpl.SwiftContext, bridgingFunction->getLoc(),
      bridgingFunction->getLoc(), AccessorKind::Get, result,
      /*async*/ false, SourceLoc(),
      /*throws*/ false, SourceLoc(), /*ThrownType=*/TypeLoc(),
      ParameterList::createEmpty(ImporterImpl.SwiftContext), referenceType,
      smartPtrType);
  getterDecl->copyFormalAccessFrom(bridgingFunction);
  getterDecl->setImplicit();
  getterDecl->setIsDynamic(false);
  getterDecl->setIsTransparent(true);
  getterDecl->setBodySynthesizer(synthesizeAsReferenceBody, bridgingFunction);
  getterDecl->setSelfAccessKind(SelfAccessKind::NonMutating);
  result->setIsGetterMutating(false);
  ClangImporter::Implementation::makeComputed(result, getterDecl, nullptr);
  return result;
}

void SwiftDeclSynthesizer::makeStructRawValuedWithBridge(
    StructDecl *structDecl, Type storedUnderlyingType, Type bridgedType,
    ArrayRef<KnownProtocolKind> synthesizedProtocolAttrs,
    MakeStructRawValuedOptions options) {
  auto &ctx = ImporterImpl.SwiftContext;

  ImporterImpl.addSynthesizedProtocolAttrs(structDecl,
                                           synthesizedProtocolAttrs);

  auto storedVarName = ctx.getIdentifier("_rawValue");
  auto computedVarName = ctx.Id_rawValue;

  // Create a variable to store the underlying value.
  VarDecl *storedVar;
  PatternBindingDecl *storedPatternBinding;
  std::tie(storedVar, storedPatternBinding) = createVarWithPattern(
      structDecl, storedVarName, storedUnderlyingType, VarDecl::Introducer::Var,
      /*isImplicit=*/true, AccessLevel::Private, AccessLevel::Private);

  // Create a computed value variable.
  auto computedVar = new (ctx) VarDecl(
      /*IsStatic*/ false, VarDecl::Introducer::Var, SourceLoc(),
      computedVarName, structDecl);
  computedVar->setInterfaceType(bridgedType);
  computedVar->setImplicit();
  computedVar->copyFormalAccessFrom(structDecl);
  computedVar->setSetterAccess(AccessLevel::Private);

  // Create the getter for the computed value variable.
  auto computedVarGetter =
      makeStructRawValueGetter(structDecl, computedVar, storedVar);
  ClangImporter::Implementation::makeComputed(computedVar, computedVarGetter,
                                              nullptr);

  // Create a pattern binding to describe the variable.
  Pattern *computedBindingPattern = createTypedNamedPattern(computedVar);
  auto *computedPatternBinding = PatternBindingDecl::createImplicit(
      ctx, StaticSpellingKind::None, computedBindingPattern,
      /*InitExpr*/ nullptr, structDecl);

  auto init =
      createRawValueBridgingConstructor(
          structDecl, computedVar, storedVar,
          {ValueConstructorFlags::WantParamNames,
           ValueConstructorFlags::WantBody});

  ConstructorDecl *unlabeledCtor = nullptr;
  if (options.contains(MakeStructRawValuedFlags::MakeUnlabeledValueInit))
    unlabeledCtor = createRawValueBridgingConstructor(
        structDecl, computedVar, storedVar, ValueConstructorFlags::WantBody);

  if (unlabeledCtor)
    structDecl->addMember(unlabeledCtor);
  structDecl->addMember(init);
  structDecl->addMember(storedPatternBinding);
  structDecl->addMember(storedVar);
  structDecl->addMember(computedPatternBinding);
  structDecl->addMember(computedVar);

  ClangImporter::Implementation::addSynthesizedTypealias(
      structDecl, ctx.Id_RawValue, bridgedType);
  ImporterImpl.RawTypes[structDecl] = bridgedType;
}

void SwiftDeclSynthesizer::makeStructRawValued(
    StructDecl *structDecl, Type underlyingType,
    ArrayRef<KnownProtocolKind> synthesizedProtocolAttrs,
    MakeStructRawValuedOptions options, CArrayProjection neededCounterpart) {
  bool needsCounterpart = neededCounterpart != CArrayProjection::Modern;
  Type counterpartType =
      importer::computeLegacyCArrayType({underlyingType, false},
                                        neededCounterpart).getType();
  ASSERT(counterpartType && "needed counterpart type should be computable");
  auto &ctx = ImporterImpl.SwiftContext;

  ImporterImpl.addSynthesizedProtocolAttrs(structDecl,
                                           synthesizedProtocolAttrs);

  // Create all the possibly-dual-projected members.

  auto getAccessLevel = [&](CArrayProjection projection) {
    // `getMaxAccessLevel()` only returns a cap (and may be `Open`, which a
    // struct member can never actually have), so clamp it against the
    // struct's own formal access, same as `getAccessLevel()` does for
    // ordinary members.
    return std::min(
        structDecl->getFormalAccess(),
        ImporterImpl.getMaxAccessLevel(projection, needsCounterpart));
  };

  bool isReadOnly = options.contains(MakeStructRawValuedFlags::ReadOnly);

  // To make sure that they print in the preferred order, we don't `addMember()`
  // the VarDecls and PatternBindingDecls until after we've added the inits.
  SmallVector<Decl *, 4> varMembers;

  // Create the stored variable for each projection. If the modern one will be
  // computed, it can't be a `let`; a read-only forwarder gets a private setter
  // instead. (Registering the C array projections makes it computed.)
  auto *var = ImporterImpl.forEachCArrayProjection(
      neededCounterpart, [&](CArrayProjection projection) -> VarDecl * {
    bool isModern = projection == CArrayProjection::Modern;
    auto access = getAccessLevel(projection);

    VarDecl *newVar;
    PatternBindingDecl *patternBinding;
    std::tie(newVar, patternBinding) = createVarWithPattern(
        structDecl, ctx.Id_rawValue,
        isModern ? underlyingType : counterpartType,
        isReadOnly && !needsCounterpart
            ? VarDecl::Introducer::Let : VarDecl::Introducer::Var,
        !isModern || options.contains(MakeStructRawValuedFlags::IsImplicit),
        access, isReadOnly ? AccessLevel::Private : access);
    assert(newVar->hasStorage());

    varMembers.push_back(patternBinding);
    varMembers.push_back(newVar);
    return newVar;
  });
  // The floor depends on `var` having been registered as a modern projection.
  ImporterImpl.applyAvailabilityFloor(var);
  VarDecl *storedVar = getDeclForCounterpartCArrayProjection(var);

  // Create constructors to initialize each projection's variable from a value
  // of its type.
  auto makeInit = [&](bool labeled) {
    auto *modernInit = ImporterImpl.forEachCArrayProjection(
        neededCounterpart,
        [&](CArrayProjection projection) -> ConstructorDecl * {
      // Hidden storage doesn't get initializers.
      if (projection == CArrayProjection::HiddenStorage)
        return nullptr;

      bool isModern = projection == CArrayProjection::Modern;

      // In addition to the obvious differences, a modern constructor uses AST
      // synthesis (`ValueConstructorFlags::WantBody`); a legacy constructor
      // uses SILGen synthesis (`MemberwiseInitKind::Regular`).
      ValueConstructorOptions ctorOptions;
      if (labeled)
        ctorOptions |= ValueConstructorFlags::WantParamNames;
      if (isModern)
        ctorOptions |= ValueConstructorFlags::WantBody;
      auto *ctor = createValueConstructor(
          structDecl, isModern ? var : storedVar, ctorOptions,
          getAccessLevel(projection));
      if (!ctorOptions.contains(ValueConstructorFlags::WantBody))
        ctor->setIsMemberwiseInitializer(MemberwiseInitKind::Regular);

      structDecl->addMember(ctor);
      return ctor;
    });
    ImporterImpl.applyAvailabilityFloor(modernInit);
    return modernInit;
  };

  if (options.contains(MakeStructRawValuedFlags::MakeUnlabeledValueInit))
    makeInit(/*labeled=*/false);
  makeInit(/*labeled=*/true);

  // Now add the vars.
  for (Decl *var : varMembers)
    structDecl->addMember(var);

  // We cannot dual-project RawValue, so use whichever type matches the current
  // projection. If there's no legacy type at all (the array is too big to
  // represent as a tuple), the modern type is all we have, regardless of
  // which projection is visible -- the struct itself is marked Internal by
  // the caller in that case, but RawValue still needs a real type.
  Type visibleRawValueType = underlyingType;
  if (neededCounterpart == CArrayProjection::Legacy
        && ImporterImpl.VisibleCArrayProjection == CArrayProjection::Legacy)
    visibleRawValueType = counterpartType;

  ClangImporter::Implementation::addSynthesizedTypealias(
      structDecl, ctx.Id_RawValue, visibleRawValueType);
  ImporterImpl.RawTypes[structDecl] = visibleRawValueType;
}

// MARK: Unions

/// Synthesizer for the body of a union field getter.
static std::pair<BraceStmt *, bool>
synthesizeUnionFieldGetterBody(AbstractFunctionDecl *afd, void *context) {
  auto getterDecl = cast<AccessorDecl>(afd);
  ASTContext &ctx = getterDecl->getASTContext();
  auto importedFieldDecl = static_cast<VarDecl *>(context);

  auto selfDecl = getterDecl->getImplicitSelfDecl();

  auto selfRef = new (ctx) DeclRefExpr(selfDecl, DeclNameLoc(),
                                       /*implicit*/ true);
  selfRef->setType(selfDecl->getInterfaceType());

  auto *reinterpreted = SwiftDeclSynthesizer::synthesizeReturnReinterpretCast(
      ctx, selfDecl->getInterfaceType(), importedFieldDecl->getInterfaceType(),
      selfRef);
  return createSingleReturnBody(ctx, reinterpreted);
}

/// Synthesizer for the body of a union field setter.
static std::pair<BraceStmt *, bool>
synthesizeUnionFieldSetterBody(AbstractFunctionDecl *afd, void *context) {
  auto setterDecl = cast<AccessorDecl>(afd);
  ASTContext &ctx = setterDecl->getASTContext();

  auto inoutSelfDecl = setterDecl->getImplicitSelfDecl();

  auto inoutSelfRef = new (ctx) DeclRefExpr(inoutSelfDecl, DeclNameLoc(),
                                            /*implicit*/ true);
  inoutSelfRef->setType(LValueType::get(inoutSelfDecl->getInterfaceType()));

  auto newValueDecl = setterDecl->getParameters()->get(0);

  auto newValueRef = new (ctx) DeclRefExpr(newValueDecl, DeclNameLoc(),
                                           /*implicit*/ true);
  newValueRef->setType(newValueDecl->getInterfaceType());

  auto addressofFn =
      cast<FuncDecl>(getBuiltinValueDecl(ctx, ctx.getIdentifier("unprotectedAddressOf")));
  ConcreteDeclRef addressofFnRef(
      addressofFn, SubstitutionMap::get(addressofFn->getGenericSignature(),
                                        {inoutSelfDecl->getInterfaceType()},
                                        LookUpConformanceInModule()));
  auto addressofFnRefExpr =
      new (ctx) DeclRefExpr(addressofFnRef, DeclNameLoc(), /*implicit*/ true);
  // FIXME: Verify ExtInfo state is correct, not working by accident.
  FunctionType::ExtInfo addressOfInfo;
  addressofFnRefExpr->setType(FunctionType::get(
      AnyFunctionType::Param::bodyAccess(inoutSelfDecl->getInterfaceType(),
                                         Identifier(),
                                         ParameterTypeFlags().withInOut(true)),
      /* yields */ {}, ctx.TheRawPointerType, addressOfInfo));

  auto *selfPtrArgs = ArgumentList::createImplicit(
      ctx, {Argument::implicitInOut(ctx, inoutSelfRef)});
  auto selfPointer =
      CallExpr::createImplicit(ctx, addressofFnRefExpr, selfPtrArgs);
  selfPointer->setType(ctx.TheRawPointerType);
  selfPointer->setThrows(nullptr);

  auto initializeFn =
      cast<FuncDecl>(getBuiltinValueDecl(ctx, ctx.getIdentifier("initialize")));
  ConcreteDeclRef initializeFnRef(
      initializeFn, SubstitutionMap::get(initializeFn->getGenericSignature(),
                                         {newValueDecl->getInterfaceType()},
                                         LookUpConformanceInModule()));
  auto initializeFnRefExpr =
      new (ctx) DeclRefExpr(initializeFnRef, DeclNameLoc(), /*implicit*/ true);
  // FIXME: Verify ExtInfo state is correct, not working by accident.
  FunctionType::ExtInfo initializeInfo;
  initializeFnRefExpr->setType(FunctionType::get(
      {AnyFunctionType::Param::bodyAccess(newValueDecl->getInterfaceType()),
       AnyFunctionType::Param::bodyAccess(ctx.TheRawPointerType)},
      /* yields */ {}, TupleType::getEmpty(ctx), initializeInfo));

  auto *initArgs =
      ArgumentList::forImplicitUnlabeled(ctx, {newValueRef, selfPointer});
  auto initialize =
      CallExpr::createImplicit(ctx, initializeFnRefExpr, initArgs);
  initialize->setType(TupleType::getEmpty(ctx));
  initialize->setThrows(nullptr);

  auto body = BraceStmt::create(ctx, SourceLoc(), {initialize}, SourceLoc(),
                                /*implicit*/ true);
  return {body, /*isTypeChecked*/ true};
}

std::pair<AccessorDecl *, AccessorDecl *>
SwiftDeclSynthesizer::makeUnionFieldAccessors(
    NominalTypeDecl *importedUnionDecl, VarDecl *importedFieldDecl) {
  auto &C = ImporterImpl.SwiftContext;

  auto getterDecl =
      makeFieldGetterDecl(ImporterImpl, importedUnionDecl, importedFieldDecl);
  getterDecl->setBodySynthesizer(synthesizeUnionFieldGetterBody,
                                 importedFieldDecl);
  getterDecl->addAttribute(new (C) TransparentAttr(/*implicit*/ true));

  auto setterDecl =
      makeFieldSetterDecl(ImporterImpl, importedUnionDecl, importedFieldDecl);
  setterDecl->setBodySynthesizer(synthesizeUnionFieldSetterBody,
                                 importedFieldDecl);
  setterDecl->addAttribute(new (C) TransparentAttr(/*implicit*/ true));

  ClangImporter::Implementation::makeComputed(importedFieldDecl, getterDecl,
                                              setterDecl);
  return {getterDecl, setterDecl};
}

static clang::DeclarationName
getAccessorDeclarationName(clang::ASTContext &Ctx, NominalTypeDecl *structDecl,
                           VarDecl *fieldDecl, const char *suffix) {
  std::string id;
  llvm::raw_string_ostream IdStream(id);
  Mangle::ASTMangler mangler(structDecl->getASTContext());
  IdStream << "$" << mangler.mangleDeclWithPrefix(structDecl, "") << "$"
           << fieldDecl->getName() << "$" << suffix;

  return clang::DeclarationName(&Ctx.Idents.get(IdStream.str()));
}

std::pair<FuncDecl *, FuncDecl *> SwiftDeclSynthesizer::makeBitFieldAccessors(
    clang::RecordDecl *structDecl, NominalTypeDecl *importedStructDecl,
    clang::FieldDecl *fieldDecl, VarDecl *importedFieldDecl) {
  clang::ASTContext &Ctx = ImporterImpl.getClangASTContext();

  // Getter: static inline FieldType get(RecordType self);
  // C++ records that are move-only or can't be passed in registers are taken
  // by const reference instead, so that reading the field neither consumes nor
  // copies the record.
  auto recordType = Ctx.getCanonicalTagType(structDecl);
  auto recordPointerType = Ctx.getPointerType(recordType);
  auto fieldType = fieldDecl->getType();
  bool getterSelfByRef = false;
  if (isa<clang::CXXRecordDecl>(structDecl)) {
    auto *def = structDecl->getDefinitionOrSelf();
    getterSelfByRef =
        !def->canPassInRegisters() ||
        getCxxValueSemanticsKind(recordType.getTypePtr(), ImporterImpl) ==
            CxxValueSemanticsKind::MoveOnly;
  }
  auto getterSelfType = getterSelfByRef
                            ? Ctx.getLValueReferenceType(recordType.withConst())
                            : recordType;

  auto cGetterName = getAccessorDeclarationName(Ctx, importedStructDecl,
                                                importedFieldDecl, "getter");
  auto cGetterType =
      Ctx.getFunctionType(fieldDecl->getType(), {getterSelfType},
                          clang::FunctionProtoType::ExtProtoInfo());
  auto cGetterDecl = createClangFunctionDecl(Ctx, structDecl->getDeclContext(),
                                         cGetterName, cGetterType);
  assert(!cGetterDecl->isExternallyVisible());

  auto getterDecl = makeFieldGetterDecl(ImporterImpl, importedStructDecl,
                                        importedFieldDecl, cGetterDecl);

  // Setter: static inline void set(FieldType newValue, RecordType *self);
  auto cSetterName = getAccessorDeclarationName(Ctx, importedStructDecl,
                                                importedFieldDecl, "setter");
  auto cSetterType = Ctx.getFunctionType(
      Ctx.VoidTy, {fieldType, recordPointerType},
      clang::FunctionProtoType::ExtProtoInfo());
  auto cSetterDecl = createClangFunctionDecl(Ctx, structDecl->getDeclContext(),
                                         cSetterName, cSetterType);
  assert(!cSetterDecl->isExternallyVisible());

  auto setterDecl = makeFieldSetterDecl(ImporterImpl, importedStructDecl,
                                        importedFieldDecl, cSetterDecl);

  ClangImporter::Implementation::makeComputed(importedFieldDecl, getterDecl,
                                              setterDecl);

  // Synthesize the getter body
  {
    auto cGetterSelf =
        createClangParmVarDecl(Ctx, cGetterDecl, nullptr, getterSelfType);
    cGetterDecl->setParams(cGetterSelf);

    auto cGetterSelfExpr = createClangDeclRefExpr(
        Ctx, cGetterSelf, getterSelfType.getNonReferenceType(),
        clang::VK_LValue);
    auto cGetterMemberExpr = clang::MemberExpr::CreateImplicit(
        Ctx, cGetterSelfExpr,
        /*isarrow=*/false, fieldDecl,
        getterSelfByRef ? fieldType.withConst() : fieldType, clang::VK_LValue,
        clang::OK_BitField);
    auto cGetterExpr = clang::ImplicitCastExpr::Create(
        Ctx, fieldType, clang::CK_LValueToRValue, cGetterMemberExpr,
        /*BasePath=*/nullptr, clang::VK_PRValue, clang::FPOptionsOverride());

    cGetterDecl->setBody(createClangReturnStmt(Ctx, cGetterExpr));
  }

  // Synthesize the setter body
  {
    auto cSetterValue =
        createClangParmVarDecl(Ctx, cSetterDecl, nullptr, fieldType);
    auto cSetterSelf =
        createClangParmVarDecl(Ctx, cSetterDecl, nullptr, recordPointerType);
    cSetterDecl->setParams({cSetterValue, cSetterSelf});

    auto cSetterSelfExpr =
        createClangDeclRefExpr(Ctx, cSetterSelf, recordPointerType);

    auto cSetterMemberExpr = clang::MemberExpr::CreateImplicit(
        Ctx, cSetterSelfExpr,
        /*isarrow=*/true, fieldDecl, fieldType, clang::VK_LValue,
        clang::OK_BitField);

    auto cSetterValueExpr =
        createClangDeclRefExpr(Ctx, cSetterValue, fieldType);

    auto cSetterExpr = clang::BinaryOperator::Create(
        Ctx, cSetterMemberExpr, cSetterValueExpr, clang::BO_Assign, fieldType,
        clang::VK_PRValue, clang::OK_Ordinary, clang::SourceLocation(),
        clang::FPOptionsOverride());

    cSetterDecl->setBody(cSetterExpr);
  }

  return {getterDecl, setterDecl};
}

/// Find the anonymous inner field declaration for the given anonymous field.
static VarDecl *findAnonymousInnerFieldDecl(VarDecl *importedFieldDecl,
                                            VarDecl *anonymousFieldDecl) {
  auto anonymousFieldType = anonymousFieldDecl->getInterfaceType();
  auto anonymousFieldTypeDecl =
      anonymousFieldType->getStructDecl();

  for (auto decl :
       anonymousFieldTypeDecl->lookupDirect(importedFieldDecl->getName())) {
    if (auto *VD = dyn_cast<VarDecl>(decl)) {
      auto *matchingDecl =
          importer::getDeclForCArrayProjectionMatching(VD, importedFieldDecl);
      ASSERT(matchingDecl && "synthesizing IndirectFieldDecl accessor body "
                             "for nonexistent C array projection");
      return matchingDecl;
    }
  }

  llvm_unreachable("couldn't find anonymous inner field decl");
}

// MARK: Indirect fields

/// Synthesize the getter body for an indirect field.
static std::pair<BraceStmt *, bool>
synthesizeIndirectFieldGetterBody(AbstractFunctionDecl *afd, void *context) {
  auto getterDecl = cast<AccessorDecl>(afd);
  auto anonymousFieldDecl = static_cast<VarDecl *>(context);

  ASTContext &ctx = getterDecl->getASTContext();
  auto selfDecl = getterDecl->getImplicitSelfDecl();
  Expr *expr = new (ctx) DeclRefExpr(selfDecl, DeclNameLoc(),
                                     /*implicit*/ true);
  expr->setType(selfDecl->getInterfaceType());

  expr = new (ctx) MemberRefExpr(expr, SourceLoc(), anonymousFieldDecl,
                                 DeclNameLoc(), /*implicit*/ true);
  expr->setType(anonymousFieldDecl->getInterfaceType());

  auto importedFieldDecl = cast<VarDecl>(getterDecl->getStorage());
  auto anonymousInnerFieldDecl =
      findAnonymousInnerFieldDecl(importedFieldDecl, anonymousFieldDecl);
  expr = new (ctx) MemberRefExpr(expr, SourceLoc(), anonymousInnerFieldDecl,
                                 DeclNameLoc(), /*implicit*/ true);
  expr->setType(anonymousInnerFieldDecl->getInterfaceType());

  return createSingleReturnBody(ctx, expr);
}

/// Synthesize the setter body for an indirect field.
static std::pair<BraceStmt *, bool>
synthesizeIndirectFieldSetterBody(AbstractFunctionDecl *afd, void *context) {
  auto setterDecl = cast<AccessorDecl>(afd);
  auto anonymousFieldDecl = static_cast<VarDecl *>(context);

  ASTContext &ctx = setterDecl->getASTContext();
  auto selfDecl = setterDecl->getImplicitSelfDecl();
  Expr *lhs = new (ctx) DeclRefExpr(selfDecl, DeclNameLoc(),
                                    /*implicit*/ true);
  lhs->setType(LValueType::get(selfDecl->getInterfaceType()));

  lhs = new (ctx) MemberRefExpr(lhs, SourceLoc(), anonymousFieldDecl,
                                DeclNameLoc(), /*implicit*/ true);
  lhs->setType(LValueType::get(anonymousFieldDecl->getInterfaceType()));

  auto importedFieldDecl = cast<VarDecl>(setterDecl->getStorage());
  auto anonymousInnerFieldDecl =
      findAnonymousInnerFieldDecl(importedFieldDecl, anonymousFieldDecl);

  lhs = new (ctx) MemberRefExpr(lhs, SourceLoc(), anonymousInnerFieldDecl,
                                DeclNameLoc(), /*implicit*/ true);
  lhs->setType(LValueType::get(anonymousInnerFieldDecl->getInterfaceType()));

  auto newValueDecl = setterDecl->getParameters()->get(0);

  auto rhs = new (ctx) DeclRefExpr(newValueDecl, DeclNameLoc(),
                                   /*implicit*/ true);
  rhs->setType(newValueDecl->getInterfaceType());

  auto assign = new (ctx) AssignExpr(lhs, SourceLoc(), rhs, /*implicit*/ true);
  assign->setType(TupleType::getEmpty(ctx));

  auto body = BraceStmt::create(ctx, SourceLoc(), {assign}, SourceLoc(),
                                /*implicit*/ true);
  return {body, /*isTypeChecked=*/true};
}

std::pair<AccessorDecl *, AccessorDecl *>
SwiftDeclSynthesizer::makeIndirectFieldAccessors(
    NominalTypeDecl *importedStructDecl,
    VarDecl *importedFieldDecl,
    VarDecl *anonymousStorageDecl) {
  auto &C = ImporterImpl.SwiftContext;

  auto getterDecl =
      makeFieldGetterDecl(ImporterImpl, importedStructDecl, importedFieldDecl);
  getterDecl->addAttribute(new (C) TransparentAttr(/*implicit*/ true));

  auto setterDecl =
      makeFieldSetterDecl(ImporterImpl, importedStructDecl, importedFieldDecl);
  setterDecl->addAttribute(new (C) TransparentAttr(/*implicit*/ true));

  ClangImporter::Implementation::makeComputed(importedFieldDecl, getterDecl,
                                              setterDecl);

  getterDecl->setBodySynthesizer(synthesizeIndirectFieldGetterBody,
                                 anonymousStorageDecl);
  setterDecl->setBodySynthesizer(synthesizeIndirectFieldSetterBody,
                                 anonymousStorageDecl);

  return {getterDecl, setterDecl};
}

// MARK: C array projections

/// Synthesize the getter body for a C array variable that forwards to its
/// other projection.
static std::pair<BraceStmt *, bool>
synthesizeCArrayProjectionGetterBody(AbstractFunctionDecl *afd, void *context) {
  auto getterDecl = cast<AccessorDecl>(afd);
  auto forwardingDecl = cast<VarDecl>(getterDecl->getStorage());
  auto storedDecl = static_cast<VarDecl *>(context);
  ASTContext &ctx = getterDecl->getASTContext();

  Expr *storedValueExpr;
  if (storedDecl->getDeclContext()->getSelfNominalTypeDecl()) {
    // auto selfDecl = `self`
    auto selfDecl = getterDecl->getImplicitSelfDecl();
    Expr *selfExpr = new (ctx) DeclRefExpr(selfDecl, DeclNameLoc(),
                                           /*implicit=*/true);
    selfExpr->setType(selfDecl->getInterfaceType());

    // storedValueExpr = `\(selfDecl).\(storedDecl)`
    storedValueExpr = new (ctx) MemberRefExpr(selfExpr, SourceLoc(), storedDecl,
                                              DeclNameLoc(), /*implicit=*/true);
  } else {
    // storedValueExpr = `\(storedDecl)`
    storedValueExpr = new (ctx) DeclRefExpr(storedDecl, DeclNameLoc(),
                                            /*implicit=*/true);
  }
  storedValueExpr->setType(storedDecl->getInterfaceType());

  // auto expr = `Builtin.reinterpretCast(\(storedValueExpr))`
  //             (to type of forwardingDecl)
  auto expr = SwiftDeclSynthesizer::synthesizeReturnReinterpretCast(
                  ctx,
                  storedValueExpr->getType(),
                  forwardingDecl->getInterfaceType(),
                  storedValueExpr);

  return createSingleReturnBody(ctx, expr);
}

/// Synthesize the setter body for a C array variable that forwards to its
/// other projection.
static std::pair<BraceStmt *, bool>
synthesizeCArrayProjectionSetterBody(AbstractFunctionDecl *afd, void *context) {
  auto setterDecl = cast<AccessorDecl>(afd);
  auto storedDecl = static_cast<VarDecl *>(context);
  ASTContext &ctx = setterDecl->getASTContext();

  Expr *storedValueExpr;
  if (storedDecl->getDeclContext()->getSelfNominalTypeDecl()) {
    // auto selfDecl = `self`
    auto selfDecl = setterDecl->getImplicitSelfDecl();
    Expr *selfExpr = new (ctx) DeclRefExpr(selfDecl, DeclNameLoc(),
                                           /*implicit=*/true);
    selfExpr->setType(LValueType::get(selfDecl->getInterfaceType()));

    // storedValueExpr = `\(selfDecl).\(storedDecl)`
    AccessSemantics semantics = setterDecl->isInitAccessor()
                                  ? AccessSemantics::DirectToStorage
                                  : AccessSemantics::Ordinary;
    storedValueExpr = new (ctx) MemberRefExpr(selfExpr, SourceLoc(), storedDecl,
                                              DeclNameLoc(), /*implicit=*/true,
                                              semantics);
  } else {
    // storedValueExpr = `\(storedDecl)`
    storedValueExpr = new (ctx) DeclRefExpr(storedDecl, DeclNameLoc(),
                                            /*implicit=*/true);
  }
  storedValueExpr->setType(LValueType::get(storedDecl->getInterfaceType()));

  // auto newValueExpr = `newValue`
  auto newValueDecl = setterDecl->getParameters()->get(0);
  auto newValueExpr = new (ctx) DeclRefExpr(newValueDecl, DeclNameLoc(),
                                            /*implicit*/ true);
  newValueExpr->setType(newValueDecl->getInterfaceType());

  // auto expr = `Builtin.reinterpretCast(\(newValueExpr))`
  //             (to type of storedDecl)
  auto expr = SwiftDeclSynthesizer::synthesizeReturnReinterpretCast(
                  ctx,
                  newValueDecl->getInterfaceType(),
                  storedDecl->getInterfaceType(),
                  newValueExpr);

  // auto assign = `\(storedValueExpr) = \(expr)`
  auto assign = new (ctx) AssignExpr(storedValueExpr, SourceLoc(), expr,
                                     /*implicit*/ true);
  assign->setType(TupleType::getEmpty(ctx));

  auto body = BraceStmt::create(ctx, SourceLoc(), {assign}, SourceLoc(),
                                /*implicit*/ true);
  return {body, /*isTypeChecked=*/true};
}

std::pair<AccessorDecl *, AccessorDecl *>
SwiftDeclSynthesizer::makeCArrayProjectionAccessors(DeclContext *dc,
                                                VarDecl *forwardingDecl,
                                                VarDecl *storedDecl) {
  auto &ctx = ImporterImpl.SwiftContext;

  auto getterDecl = makeFieldGetterDecl(ImporterImpl, dc, forwardingDecl);
  getterDecl->addAttribute(new (ctx) TransparentAttr(/*implicit=*/true));
  getterDecl->setBodySynthesizer(synthesizeCArrayProjectionGetterBody, storedDecl);

  // If the stored projection is read-only, don't install a setter on the
  // forwarding projection either.
  AccessorDecl *setterDecl = nullptr;
  if (!storedDecl->isLet()) {
    setterDecl = makeFieldSetterDecl(ImporterImpl, dc, forwardingDecl);
    setterDecl->addAttribute(new (ctx) TransparentAttr(/*implicit=*/true));
    setterDecl->setBodySynthesizer(synthesizeCArrayProjectionSetterBody,
                                   storedDecl);
  }

  ClangImporter::Implementation::makeComputed(forwardingDecl, getterDecl,
                                              setterDecl);

  return {getterDecl, setterDecl};
}

void SwiftDeclSynthesizer::registerCArrayProjections(
    Decl *modern, Decl *counterpart, bool addAlternate,
    CArrayProjection counterpartProjection) {
  auto &ctx = ImporterImpl.SwiftContext;
  auto addAttrs = [&](ValueDecl *current, CArrayProjection projection,
                      ValueDecl *counterpart) {
    current->addAttribute(new (ctx)
                            CArrayProjectionAttr(projection, counterpart));

    if (ImporterImpl.VisibleCArrayProjection != projection
            && !isa<AccessorDecl>(current))
      current->addAttribute(new (ctx)
                              UsableFromInlineAttr(/*implicit=*/true));
  };

  PrettyStackTraceDecl debugStack("registering C array projections of", modern);

  ASSERT(counterpartProjection != CArrayProjection::Modern &&
         "counterpart of the modern projection can't be modern");

  // In practice, we should only have dual projections for ValueDecls.
  auto modernVD = cast<ValueDecl>(modern);
  auto counterpartVD = cast_or_null<ValueDecl>(counterpart);

  // Guard against recursion or re-registration.
  if (auto *existing =
          modernVD->getAttrs().getAttribute<CArrayProjectionAttr>()) {
    ASSERT(existing->getProjection() == CArrayProjection::Modern &&
           existing->getCounterpart() == counterpartVD &&
           "C array projections registered twice with different counterparts");

    // If we're re-registering, the original registration may not have passed
    // `addAlternate`, so add it before we return (it's idempotent anyway).
    if (addAlternate && counterpartVD)
      ImporterImpl.addAlternateDecl(modernVD, counterpartVD);
    return;
  }

  // Mark the modern projection even if there's no counterpart so we give it
  // the right availability.
  addAttrs(modernVD, CArrayProjection::Modern, counterpartVD);

  if (counterpartVD) {
    addAttrs(counterpartVD, counterpartProjection, modernVD);

    if (addAlternate)
      ImporterImpl.addAlternateDecl(modernVD, counterpartVD);
  }

  // If we imported a stored property or global, we need to create
  // accessors for the modern decl to forward to its stored counterpart.
  if (auto modernVar = dyn_cast<VarDecl>(modernVD)) {
    auto counterpartVar = cast_or_null<VarDecl>(counterpartVD);
    if (counterpartVar && counterpartVar->hasStorage()) {
      makeCArrayProjectionAccessors(modernVar->getDeclContext(), modernVar,
                                    counterpartVar);
    }

    // Now that we've installed their accessors, we can assert this: modern
    // projections can never be stored.
    ASSERT(!modernVar->hasStorage() &&
           "modern C array projection should not be stored");
  }

  // If we're using (computed) storage decls, register the accessors too.
  if (auto modernASD = dyn_cast<AbstractStorageDecl>(modernVD)) {
    auto counterpartASD = cast_or_null<AbstractStorageDecl>(counterpartVD);

    for (auto modernAD : modernASD->getAllAccessors()) {
      auto counterpartAD =
          counterpartASD
              ? counterpartASD->getAccessor(modernAD->getAccessorKind())
              : nullptr;
      registerCArrayProjections(modernAD, counterpartAD);
    }
  }

  // Contrariwise, when a storage declaration is synthesized from an accessor,
  // we must recursively register it. There are a couple ways that can happen.
  
  auto registerImplicitStorage = [&](AbstractStorageDecl *modernStorage,
                                     AbstractStorageDecl *counterpartStorage) {
    if (!modernStorage || modernStorage == counterpartStorage)
      return;

    // ClangImporter ignores alternates of alternates, and `modernStorage` is an
    // alternate of `modernVD`, so we'll need to do the `addAlternateDecl` by
    // hand.
    registerCArrayProjections(modernStorage, counterpartStorage,
                              /*addAlternate=*/false);

    if (counterpartStorage)
      ImporterImpl.addAlternateDecl(modernVD, counterpartStorage);
  };

  // Global functions turned into accessors using import-as-member.
  if (auto *modernAccessor = dyn_cast<AccessorDecl>(modernVD)) {
    auto *modernStorage = dyn_cast<VarDecl>(modernAccessor->getStorage());
    auto *counterpartAccessor = cast_or_null<AccessorDecl>(counterpartVD);

    // Distinguish import-as-member properties (whose accessors are registered
    // first) from ordinary properties and variables (whose storage is
    // registered first).
    //
    // We need an extra recursion guard here to protect against stored
    // variables. A stored variable looks like this:
    //
    //   MODERN PROJECTIONS                     COUNTERPART PROJECTIONS
    //
    //    ┌──────────────┐                         ┌──────────────┐
    //    │    VarDecl   │◀──────counterpart──────▶│   VarDecl    │
    //    │  (computed)  │                         │   (stored)   │
    //    └┬┬────────────┘                         └──────────────┘
    //     ││ ┌──────────┐
    //     │└▶│  getter  │───────counterpart──────▶ nullptr
    //     │  └──────────┘
    //     │  ┌──────────┐
    //     └─▶│  setter  │───────counterpart──────▶ nullptr
    //        └──────────┘
    //
    // We're currently processing one of the modern accessors, which has no
    // counterpart (stored properties don't have accessors). Since
    // there's no counterpart accessor, we would end up assuming there isn't any
    // counterpart storage either, and so we would try to re-register the modern
    // VarDecl as a modern-only decl. This would trip the `ASSERT()` in the main
    // recursion guard above.
    //
    // Fortunately, in this scenario we have already registered the modern and
    // counterpart VarDecls, so all we need to do is detect that the modern
    // storage has already been registered and refuse to recurse.
    if (modernStorage &&
        !modernStorage->getAttrs().hasAttribute<CArrayProjectionAttr>())
      registerImplicitStorage(
          modernStorage,
          counterpartAccessor
              ? dyn_cast<VarDecl>(counterpartAccessor->getStorage())
              : nullptr);
  }

  // Subscripts synthesized from ObjC object subscript methods.
  if (isa<FuncDecl>(modernVD)) {
    auto findSubscript = [&](ValueDecl *func) -> SubscriptDecl * {
      if (func)
        for (auto *alternate : ImporterImpl.getAlternateDecls(func))
          if (auto *subscript = dyn_cast<SubscriptDecl>(alternate))
            return subscript;
      return nullptr;
    };
    registerImplicitStorage(findSubscript(modernVD),
                            findSubscript(counterpartVD));
  }

  // If an operator was synthesized from a function (rather than the function
  // being directly imported as an operator), there is one for each projection
  // and they are projections of each other too.
  if (auto *modernFunc = dyn_cast<FuncDecl>(modernVD)) {
    if (!modernFunc->isOperator()) {
      if (auto *modernOp =
              ImporterImpl.getCXXSynthesizedOperatorFunc(modernFunc)) {
        auto *counterpartOp = counterpartVD
                   ? ImporterImpl.getCXXSynthesizedOperatorFunc(counterpartVD)
                   : nullptr;
        registerCArrayProjections(modernOp, counterpartOp,
                                  /*addAlternate=*/false);
      }
    }
  }
}

// MARK: Enum RawValue initializers

/// Clone a literal expression for use in pattern matching.
/// Based on cloneRawLiteralExpr from DerivedConformanceRawRepresentable.cpp
static LiteralExpr *cloneRawLiteralExpr(ASTContext &C, LiteralExpr *expr) {
  LiteralExpr *clone;
  if (auto intLit = dyn_cast<IntegerLiteralExpr>(expr)) {
    clone = new (C) IntegerLiteralExpr(intLit->getDigitsText(), expr->getLoc(),
                                       /*implicit*/ true);
    if (intLit->isNegative())
      cast<IntegerLiteralExpr>(clone)->setNegative(expr->getLoc());
  } else if (isa<NilLiteralExpr>(expr)) {
    clone = new (C) NilLiteralExpr(expr->getLoc());
  } else if (auto stringLit = dyn_cast<StringLiteralExpr>(expr)) {
    clone = new (C) StringLiteralExpr(stringLit->getValue(), expr->getLoc());
  } else if (auto floatLit = dyn_cast<FloatLiteralExpr>(expr)) {
    clone = new (C) FloatLiteralExpr(floatLit->getDigitsText(), expr->getLoc(),
                                     /*implicit*/ true);
    if (floatLit->isNegative())
      cast<FloatLiteralExpr>(clone)->setNegative(expr->getLoc());
  } else {
    llvm_unreachable("invalid raw literal expr");
  }
  clone->setImplicit();
  return clone;
}

/// Synthesize the body of \c init?(rawValue:RawType) for an imported enum.
///
/// For non-frozen (open) enums, this generates:
///   init?(rawValue: RawType) {
///     self = Builtin.reinterpretCast(rawValue)
///   }
/// This allows arbitrary raw values for C compatibility.
///
/// For frozen (closed) enums, this generates:
///   init?(rawValue: RawType) {
///     switch rawValue {
///     case <value1>, <value2>, ...:
///       self = Builtin.reinterpretCast(rawValue)
///     default:
///       return nil
///     }
///   }
/// This ensures that only declared raw values are accepted.
static std::pair<BraceStmt *, bool>
synthesizeEnumRawValueConstructorBody(AbstractFunctionDecl *afd,
                                      void *context) {
  ASTContext &ctx = afd->getASTContext();

  auto ctorDecl = cast<ConstructorDecl>(afd);
  auto enumDecl = static_cast<EnumDecl *>(context);
  auto selfDecl = ctorDecl->getImplicitSelfDecl();
  auto selfRef = new (ctx) DeclRefExpr(selfDecl, DeclNameLoc(),
                                       /*implicit*/ true);
  selfRef->setType(LValueType::get(selfDecl->getTypeInContext()));

  auto *paramRef = createParamRefExpr(ctorDecl, 0);

  auto rawTy = enumDecl->getRawType();
  auto enumTy = enumDecl->getDeclaredInterfaceType();
  auto *reinterpreted =
      SwiftDeclSynthesizer::synthesizeReturnReinterpretCast(
          ctx, rawTy, enumTy, paramRef);

  auto assign = new (ctx) AssignExpr(selfRef, SourceLoc(), reinterpreted,
                                     /*implicit*/ true);
  assign->setType(TupleType::getEmpty(ctx));

  // Check if the enum is frozen (closed). If so, we need to validate
  // that the raw value is one of the declared cases.
  bool isFrozen = enumDecl->getAttrs().hasAttribute<FrozenAttr>();

  if (isFrozen) {
    // For frozen enums, generate a switch statement to validate the raw value.

    // Collect all case labels for valid enum values
    SmallVector<CaseLabelItem, 8> validCaseLabels;
    for (auto *elt : enumDecl->getAllElements()) {
      // Get the raw value literal for this element
      auto rawValueExpr = elt->getRawValueExpr();
      if (!rawValueExpr)
        continue;

      // Clone the raw value expression for pattern matching
      auto *litExpr = cloneRawLiteralExpr(ctx, rawValueExpr);
      auto *litPat = ExprPattern::createImplicit(ctx, litExpr, ctorDecl);

      // Add to the list of valid case labels
      validCaseLabels.emplace_back(litPat);
    }

    // Create a single case statement with all valid raw values
    // All valid values perform the same action: reinterpret cast
    auto *caseBody = BraceStmt::create(ctx, SourceLoc(), {assign},
                                       SourceLoc(), /*implicit*/ true);
    auto *validCase = CaseStmt::createImplicit(ctx, CaseParentKind::Switch,
                                               validCaseLabels, caseBody);

    // Create default case that returns nil
    auto *defaultPattern = AnyPattern::createImplicit(ctx);
    auto defaultLabelItem = CaseLabelItem(defaultPattern);

    auto *failStmt = new (ctx) FailStmt(SourceLoc(), SourceLoc(), /*implicit*/ true);
    auto *defaultBody = BraceStmt::create(ctx, SourceLoc(), {failStmt},
                                          SourceLoc(), /*implicit*/ true);

    auto *defaultCase = CaseStmt::createImplicit(ctx, CaseParentKind::Switch,
                                                 {defaultLabelItem}, defaultBody);

    // Create the switch statement
    auto *switchParamRef = createParamRefExpr(ctorDecl, 0);

    auto *switchStmt = SwitchStmt::create(LabeledStmtInfo(), SourceLoc(),
                                          switchParamRef, SourceLoc(),
                                          {validCase, defaultCase}, SourceLoc(), SourceLoc(), ctx);

    auto body = BraceStmt::create(ctx, SourceLoc(), {switchStmt}, SourceLoc(),
                                  /*implicit*/ true);
    // Return isTypeChecked=false because the switch statement contains patterns
    // and expressions that need type inference and semantic analysis.
    return {body, /*isTypeChecked=*/false};
  }

  // For non-frozen enums, use the simple reinterpret cast approach
  auto *ret = ReturnStmt::createImplicit(ctx, /*expr*/ nullptr);

  auto body = BraceStmt::create(ctx, SourceLoc(), {assign, ret}, SourceLoc(),
                                /*implicit*/ true);
  // Return isTypeChecked=true because all types are explicitly set
  // and no type inference is needed.
  return {body, /*isTypeChecked=*/true};
}

ConstructorDecl *
SwiftDeclSynthesizer::makeEnumRawValueConstructor(EnumDecl *enumDecl) {
  ASTContext &C = ImporterImpl.SwiftContext;
  auto rawTy = enumDecl->getRawType();

  auto param = new (C) ParamDecl(SourceLoc(), SourceLoc(), C.Id_rawValue,
                                 SourceLoc(), C.Id_rawValue, enumDecl);
  param->setSpecifier(ParamSpecifier::Default);
  param->setInterfaceType(rawTy);

  auto paramPL = ParameterList::createWithoutLoc(param);

  DeclName name(C, DeclBaseName::createConstructor(), paramPL);
  auto *ctorDecl =
      new (C) ConstructorDecl(name, enumDecl->getLoc(),
                              /*Failable=*/true, /*FailabilityLoc=*/SourceLoc(),
                              /*Async=*/false, /*AsyncLoc=*/SourceLoc(),
                              /*Throws=*/false, /*ThrowsLoc=*/SourceLoc(),
                              /*ThrownType=*/TypeLoc(), paramPL,
                              /*GenericParams=*/nullptr, enumDecl);
  ctorDecl->setImplicit();
  ctorDecl->setSynthesized();
  ctorDecl->copyFormalAccessFrom(enumDecl);
  ctorDecl->setBodySynthesizer(synthesizeEnumRawValueConstructorBody, enumDecl);
  return ctorDecl;
}

// MARK: Enum RawValue getters & setters

/// Synthesizer callback for an enum's rawValue getter.
static std::pair<BraceStmt *, bool>
synthesizeEnumRawValueGetterBody(AbstractFunctionDecl *afd, void *context) {
  auto getterDecl = cast<AccessorDecl>(afd);
  auto enumDecl = static_cast<EnumDecl *>(context);
  auto rawTy = enumDecl->getRawType();
  auto enumTy = enumDecl->getDeclaredInterfaceType();

  ASTContext &ctx = getterDecl->getASTContext();
  auto *selfDecl = getterDecl->getImplicitSelfDecl();
  auto selfRef = new (ctx) DeclRefExpr(selfDecl, DeclNameLoc(),
                                       /*implicit*/ true);
  selfRef->setType(selfDecl->getTypeInContext());

  auto *reinterpreted =
      SwiftDeclSynthesizer::synthesizeReturnReinterpretCast(
          ctx, enumTy, rawTy, selfRef);

  return createSingleReturnBody(ctx, reinterpreted);
}

static AccessorDecl *makeRawValueGetterDecl(ASTContext &C,
                                            VarDecl *storageVar,
                                            Type returnTy,
                                            NominalTypeDecl *parentDecl) {
  auto *params = ParameterList::createEmpty(C);
  auto getterDecl = AccessorDecl::create(
      C,
      /*declLoc=*/SourceLoc(),
      /*AccessorKeywordLoc=*/SourceLoc(), AccessorKind::Get, storageVar,
      /*Async=*/false, /*AsyncLoc=*/SourceLoc(),
      /*Throws=*/false,
      /*ThrowsLoc=*/SourceLoc(), /*ThrownType=*/TypeLoc(),
      params, returnTy, parentDecl);
  getterDecl->setImplicit();
  getterDecl->setIsObjC(false);
  getterDecl->setIsDynamic(false);
  getterDecl->setIsTransparent(false);
  getterDecl->copyFormalAccessFrom(parentDecl);
  return getterDecl;
}

// Build the rawValue getter for an imported NS_ENUM.
//   enum NSSomeEnum: RawType {
//     var rawValue: RawType {
//       return Builtin.reinterpretCast(self)
//     }
//   }
// Unlike a standard init(rawValue:) enum initializer, this does a reinterpret
// cast in order to preserve unknown or future cases from C.
void SwiftDeclSynthesizer::makeEnumRawValueGetter(EnumDecl *enumDecl,
                                                  VarDecl *rawValueDecl) {
  auto &C = ImporterImpl.SwiftContext;
  auto getterDecl = makeRawValueGetterDecl(C, rawValueDecl,
                                           enumDecl->getRawType(), enumDecl);
  getterDecl->setBodySynthesizer(synthesizeEnumRawValueGetterBody, enumDecl);
  ClangImporter::Implementation::makeComputed(rawValueDecl, getterDecl,
                                              nullptr);
}

// MARK: Struct RawValue getters

/// Synthesizer for the rawValue getter for an imported struct.
static std::pair<BraceStmt *, bool>
synthesizeStructRawValueGetterBody(AbstractFunctionDecl *afd, void *context) {
  auto getterDecl = cast<AccessorDecl>(afd);
  VarDecl *storedVar = static_cast<VarDecl *>(context);

  ASTContext &ctx = getterDecl->getASTContext();
  auto *selfDecl = getterDecl->getImplicitSelfDecl();
  auto selfRef = new (ctx) DeclRefExpr(selfDecl, DeclNameLoc(),
                                       /*implicit*/ true);
  selfRef->setType(selfDecl->getTypeInContext());

  auto storedType = storedVar->getInterfaceType();
  auto storedRef = new (ctx)
      MemberRefExpr(selfRef, SourceLoc(), storedVar, DeclNameLoc(),
                    /*Implicit=*/true, AccessSemantics::DirectToStorage);
  storedRef->setType(storedType);

  Expr *result = storedRef;

  Type computedType = getterDecl->getResultInterfaceType();
  if (!computedType->isEqual(storedType)) {
    auto bridge = new (ctx) BridgeFromObjCExpr(storedRef, computedType);
    bridge->setType(computedType);

    result = CoerceExpr::createImplicit(ctx, bridge, computedType);
  }

  return createSingleReturnBody(ctx, result);
}

AccessorDecl *SwiftDeclSynthesizer::makeStructRawValueGetter(
    StructDecl *structDecl, VarDecl *computedVar, VarDecl *storedVar) {
  assert(storedVar->hasStorage());

  auto &C = ImporterImpl.SwiftContext;
  auto getterDecl = makeRawValueGetterDecl(C, computedVar,
                                           computedVar->getInterfaceType(),
                                           structDecl);
  getterDecl->setBodySynthesizer(synthesizeStructRawValueGetterBody, storedVar);
  return getterDecl;
}

// MARK: ObjC subscripts

AccessorDecl *SwiftDeclSynthesizer::buildSubscriptGetterDecl(
    SubscriptDecl *subscript, const FuncDecl *getter, Type elementTy,
    DeclContext *dc, ParamDecl *index) {
  auto &C = ImporterImpl.SwiftContext;
  auto loc = getter->getLoc();

  auto *params = ParameterList::create(C, index);

  // Create the getter thunk.
  auto thunk = AccessorDecl::create(
      C,
      /*declLoc=*/loc,
      /*AccessorKeywordLoc=*/SourceLoc(), AccessorKind::Get, subscript,
      /*Async=*/false, /*AsyncLoc=*/SourceLoc(),
      /*Throws=*/false,
      /*ThrowsLoc=*/SourceLoc(), /*ThrownType=*/TypeLoc(),
      params, elementTy, dc, getter->getClangNode());

  if (auto objcAttr = getter->getAttrs().getAttribute<ObjCAttr>())
    thunk->addAttribute(objcAttr->clone(C));
  thunk->setIsObjC(getter->isObjC());
  thunk->setIsDynamic(getter->isDynamic());
  // FIXME: Should we record thunks?

  return thunk;
}

AccessorDecl *SwiftDeclSynthesizer::buildSubscriptSetterDecl(
    SubscriptDecl *subscript, const FuncDecl *setter, Type elementInterfaceTy,
    DeclContext *dc, ParamDecl *index) {
  auto &C = ImporterImpl.SwiftContext;
  auto loc = setter->getLoc();

  // Objective-C subscript setters are imported with a function type
  // such as:
  //
  //   (self) -> (value, index) -> ()
  //
  // Build a setter thunk with the latter signature that maps to the
  // former.
  auto valueIndex = setter->getParameters();

  auto paramVarDecl = new (C) ParamDecl(SourceLoc(), SourceLoc(), Identifier(),
                                        loc, valueIndex->get(0)->getName(), dc);
  paramVarDecl->setSpecifier(ParamSpecifier::Default);
  paramVarDecl->setInterfaceType(elementInterfaceTy);

  auto valueIndicesPL = ParameterList::create(C, {paramVarDecl, index});

  // Create the setter thunk.
  auto thunk = AccessorDecl::create(
      C,
      /*declLoc=*/setter->getLoc(),
      /*AccessorKeywordLoc=*/SourceLoc(), AccessorKind::Set, subscript,
      /*Async=*/false, /*AsyncLoc=*/SourceLoc(),
      /*Throws=*/false,
      /*ThrowsLoc=*/SourceLoc(), /*ThrownType=*/TypeLoc(),
      valueIndicesPL, TupleType::getEmpty(C), dc,
      setter->getClangNode());

  if (auto objcAttr = setter->getAttrs().getAttribute<ObjCAttr>())
    thunk->addAttribute(objcAttr->clone(C));
  thunk->setIsObjC(setter->isObjC());
  thunk->setIsDynamic(setter->isDynamic());

  return thunk;
}

ParamDecl *SwiftDeclSynthesizer::cloneParamForForwarding(
    ASTContext &ctx, ParamDecl *param, const Twine &nameIfUnnamed) {
  auto *clonedParam = ParamDecl::clone(ctx, param);
  // Cloning drops the default argument the importer type-checked up front.
  if (param->getDefaultArgumentKind() == DefaultArgumentKind::Normal &&
      param->hasDefaultExpr()) {
    clonedParam->setTypeCheckedDefaultExpr(param->getTypeCheckedDefaultExpr());
    SmallString<0> scratch;
    clonedParam->setDefaultValueStringRepresentation(
        param->getDefaultValueStringRepresentation(scratch));
    assert(scratch.empty() && "imported default arguments store their text");
  }
  if (clonedParam->getName().empty())
    clonedParam->setName(ctx.getIdentifier(nameIfUnnamed.str()));
  return clonedParam;
}

// MARK: C++ subscripts

Expr *SwiftDeclSynthesizer::synthesizeReturnReinterpretCast(ASTContext &ctx,
                                                            Type givenType,
                                                            Type exprType,
                                                            Expr *baseExpr) {
  auto reinterpretCast = cast<FuncDecl>(
      getBuiltinValueDecl(ctx, ctx.getIdentifier("reinterpretCast")));

  SubstitutionMap subMap = SubstitutionMap::get(
      reinterpretCast->getGenericSignature(), {givenType, exprType},
      LookUpConformanceInModule());
  ConcreteDeclRef concreteDeclRef(reinterpretCast, subMap);
  auto reinterpretCastRef =
      new (ctx) DeclRefExpr(concreteDeclRef, DeclNameLoc(), /*implicit*/ true);
  // FIXME: Verify ExtInfo state is correct, not working by accident.
  FunctionType::ExtInfo info;
  reinterpretCastRef->setType(FunctionType::get(
      {FunctionType::Param::bodyAccess(givenType)}, /* yields */ {}, exprType,
      info));

  auto *argList = ArgumentList::forImplicitUnlabeled(ctx, {baseExpr});
  auto reinterpreted =
      CallExpr::createImplicit(ctx, reinterpretCastRef, argList);
  reinterpreted->setType(exprType);
  reinterpreted->setThrows(nullptr);
  return reinterpreted;
}

/// Synthesizer callback for a subscript getter or a getter for a
/// dereference property (`var pointee`). If the getter's implementation returns
/// an UnsafePointer or UnsafeMutablePointer, it unwraps the pointer and returns
/// the underlying value.
static std::pair<BraceStmt *, bool>
synthesizeUnwrappingGetterOrAddressGetterBody(AbstractFunctionDecl *afd,
                                              void *context, bool isAddress) {
  auto getterDecl = cast<AccessorDecl>(afd);
  auto getterImpl = static_cast<FuncDecl *>(context);

  ASTContext &ctx = getterDecl->getASTContext();

  auto selfArg = createSelfArg(getterDecl);
  auto arguments = createForwardingParamRefExprs(getterDecl);

  Type elementTy = getterDecl->getResultInterfaceType();

  auto *getterImplCallExpr =
      createAccessorImplCallExpr(getterImpl, selfArg, arguments);

  // This default handles C++'s operator[] that returns a value type.
  Expr *propertyExpr = getterImplCallExpr;

  // FIXME: Make getAnyPointerElementType accept an optional or return an
  // optional pair. A contract where the out parameter is set whenever the
  // result is non-null invites human error.
  const PointerTypeKind invalidPtrKind = PointerTypeKind(~0U);
  PointerTypeKind ptrKind = invalidPtrKind;

  // The following check returns true if the subscript operator returns a
  // C++ reference type. This check actually checks to see if the type is
  // a pointer type, but this does not apply to C pointers because they
  // are Optional types when imported. TODO: Use a more obvious check
  // here.
  if (!isAddress &&
      getterImpl->getResultInterfaceType()->getAnyPointerElementType(ptrKind)) {
    ASSERT(ptrKind != invalidPtrKind);

    // `getterImpl` can return either UnsafePointer or
    // UnsafeMutablePointer. Retrieve the corresponding `.pointee`
    // declaration.
    VarDecl *pointeePropertyDecl = ctx.getPointerPointeePropertyDecl(ptrKind);

    // Handle operator[] that returns a reference type.
    SubstitutionMap subMap =
        SubstitutionMap::get(ctx.getUnsafePointerDecl()->getGenericSignature(),
                             {elementTy}, LookUpConformanceInModule());
    auto pointeePropertyRefExpr = new (ctx) MemberRefExpr(
        getterImplCallExpr, SourceLoc(),
        ConcreteDeclRef(pointeePropertyDecl, subMap), DeclNameLoc(),
        /*implicit*/ true);
    pointeePropertyRefExpr->setType(elementTy);
    propertyExpr = pointeePropertyRefExpr;
  }
  // Cast an 'address' result from a mutable pointer if needed.
  if (isAddress &&
      getterImpl->getResultInterfaceType()->isUnsafeMutablePointer())
    propertyExpr = SwiftDeclSynthesizer::synthesizeReturnReinterpretCast(
        ctx, getterImpl->getResultInterfaceType(), elementTy, propertyExpr);

  return createSingleReturnBody(ctx, propertyExpr);
}

static std::pair<BraceStmt *, bool>
synthesizeUnwrappingGetterBody(AbstractFunctionDecl *afd, void *context) {
  return synthesizeUnwrappingGetterOrAddressGetterBody(afd, context,
                                                       /*isAddress=*/false);
}

static std::pair<BraceStmt *, bool>
synthesizeUnwrappingAddressGetterBody(AbstractFunctionDecl *afd,
                                      void *context) {
  return synthesizeUnwrappingGetterOrAddressGetterBody(afd, context,
                                                       /*isAddress=*/true);
}

/// Synthesizer callback for a subscript setter or a setter for a dereference
/// property (`var pointee`).
static std::pair<BraceStmt *, bool>
synthesizeUnwrappingSetterBody(AbstractFunctionDecl *afd, void *context) {
  auto setterDecl = cast<AccessorDecl>(afd);
  auto setterImpl = static_cast<FuncDecl *>(context);

  ASTContext &ctx = setterDecl->getASTContext();

  auto selfArg = createSelfArg(setterDecl);
  DeclRefExpr *valueParamRefExpr = createParamRefExpr(setterDecl, 0);
  auto arguments = createForwardingParamRefExprs(setterDecl, /*startIdx=*/1);

  Type elementTy = valueParamRefExpr->getDecl()->getInterfaceType();

  auto *setterImplCallExpr =
      createAccessorImplCallExpr(setterImpl, selfArg, arguments);

  VarDecl *pointeePropertyDecl =
      ctx.getPointerPointeePropertyDecl(PTK_UnsafeMutablePointer);

  SubstitutionMap subMap = SubstitutionMap::get(
      ctx.getUnsafeMutablePointerDecl()->getGenericSignature(), {elementTy},
      LookUpConformanceInModule());
  auto pointeePropertyRefExpr = new (ctx)
      MemberRefExpr(setterImplCallExpr, SourceLoc(),
                    ConcreteDeclRef(pointeePropertyDecl, subMap), DeclNameLoc(),
                    /*implicit*/ true);
  pointeePropertyRefExpr->setType(LValueType::get(elementTy));

  auto assignExpr = new (ctx)
      AssignExpr(pointeePropertyRefExpr, SourceLoc(), valueParamRefExpr,
                 /*implicit*/ true);
  assignExpr->setType(TupleType::getEmpty(ctx));

  auto body = BraceStmt::create(ctx, SourceLoc(),
                                {
                                    assignExpr,
                                },
                                SourceLoc());
  return {body, /*isTypeChecked*/ true};
}

static std::pair<BraceStmt *, bool>
synthesizeUnwrappingAddressSetterBody(AbstractFunctionDecl *afd,
                                      void *context) {
  auto setterDecl = cast<AccessorDecl>(afd);
  auto setterImpl = static_cast<FuncDecl *>(context);

  ASTContext &ctx = setterDecl->getASTContext();

  auto selfArg = createSelfArg(setterDecl);
  auto arguments = createForwardingParamRefExprs(setterDecl);

  auto *setterImplCallExpr =
      createAccessorImplCallExpr(setterImpl, selfArg, arguments);

  return createSingleReturnBody(ctx, setterImplCallExpr);
}

SubscriptDecl *SwiftDeclSynthesizer::makeSubscript(FuncDecl *getter,
                                                   FuncDecl *setter) {
  assert((getter || setter) &&
         "getter or setter required to generate subscript");

  // If only a setter (imported from non-const `operator[]`) is defined,
  // generate both get & set accessors from it.
  FuncDecl *getterImpl = getter ? getter : setter;
  FuncDecl *setterImpl = setter;

  // Get the return type wrapped in `Unsafe(Mutable)Pointer<T>`.
  const auto rawElementTy = getterImpl->getResultInterfaceType();
  // Unwrap `T`. Use rawElementTy for return by value.
  const auto elementTy = rawElementTy->getAnyPointerElementType()
                             ? rawElementTy->getAnyPointerElementType()
                             : rawElementTy;

  auto &ctx = ImporterImpl.SwiftContext;

  SmallVector<ParamDecl *> paramVec;
  for (auto [i, param] : llvm::enumerate(*getterImpl->getParameters()))
    paramVec.push_back(
        cloneParamForForwarding(ctx, param, "__index" + Twine(i)));
  auto bodyParams = ParameterList::create(ctx, paramVec);
  DeclName name(ctx, DeclBaseName::createSubscript(), bodyParams);
  auto dc = getterImpl->getDeclContext();

  SubscriptDecl *subscript;
  if (auto ClangN = getterImpl->getClangNode()) {
    subscript = SubscriptDecl::createImported(
        ctx, name, getterImpl->getLoc(), bodyParams, getterImpl->getLoc(),
        elementTy, dc, getterImpl->getGenericParams(), ClangN);
  } else {
    // getterImpl may lack an associated ClangNode if it is synthesized,
    // e.g., if it is a cloned from a base class member due to inheritance.
    subscript = SubscriptDecl::create(
        ctx, name, SourceLoc(), StaticSpellingKind::None, getterImpl->getLoc(),
        bodyParams, getterImpl->getLoc(), elementTy, dc,
        getterImpl->getGenericParams());
  }
  subscript->copyFormalAccessFrom(getterImpl);

  bool elementIsNoncopyable = false;
  if (auto *nominal = elementTy->getAnyNominal()) {
    if (auto *clangDecl =
            dyn_cast_or_null<clang::RecordDecl>(nominal->getClangDecl())) {
      auto declTy =
          ImporterImpl.getClangASTContext().getCanonicalTagType(clangDecl);
      elementIsNoncopyable =
          getCxxValueSemanticsKind(declTy.getTypePtr(), ImporterImpl) ==
          CxxValueSemanticsKind::MoveOnly;
    }
  }

  // A getter for a non-Escapable element returned indirectly would have to go
  // through 'UnsafePointer.pointee', which requires an Escapable pointee. The
  // element type may refer to the generic parameters of a templated operator.
  bool elementIsNonEscapable =
      !getterImpl->mapTypeIntoEnvironment(elementTy)->isEscapable();
  bool useAddress = rawElementTy->getAnyPointerElementType() &&
                    (elementIsNoncopyable || elementIsNonEscapable);

  // Foreign references (e.g., FRT* or FRT&) are directly mapped to the FRT
  // class type rather than UnsafeMutablePointer<FRT>, and isn't something we
  // can synthesize a valid setter for.
  //
  // ty->isForeignReferenceType() implies !ty->getAnyPointerElementType().
  if (rawElementTy->isForeignReferenceType())
    setterImpl = nullptr;

  AccessorDecl *getterDecl = AccessorDecl::create(
      ctx, getterImpl->getLoc(), getterImpl->getLoc(),
      useAddress ? AccessorKind::Address : AccessorKind::Get, subscript,
      /*async*/ false, SourceLoc(),
      /*throws*/ false, SourceLoc(),
      /*ThrownType=*/TypeLoc(), bodyParams,
      useAddress ? elementTy->wrapInPointer(PTK_UnsafePointer) : elementTy, dc);
  getterDecl->copyFormalAccessFrom(subscript);
  if (!useAddress)
    getterDecl->setImplicit();
  getterDecl->setIsDynamic(false);
  getterDecl->setIsTransparent(true);
  getterDecl->setBodySynthesizer(useAddress
                                     ? synthesizeUnwrappingAddressGetterBody
                                     : synthesizeUnwrappingGetterBody,
                                 getterImpl);
  // Only the getter is recorded: a synthesized setter takes 'newValue' ahead of
  // the source's parameters, and inference already gives it a dependency at
  // least as wide as the source's.
  ImporterImpl.recordForwardingSource(getterDecl, getterImpl);

  if (getterImpl->isMutating()) {
    getterDecl->setSelfAccessKind(SelfAccessKind::Mutating);
    subscript->setIsGetterMutating(true);
  }
  // Propagate @_addressableSelf to the new getter. We need to maintain the
  // ability to safely return inner pointers to 'this'.
  if (getterImpl->getAttrs().hasAttribute<AddressableSelfAttr>())
    getterDecl->addAttribute(new (ctx) AddressableSelfAttr(/*Implicit=*/true));

  AccessorDecl *setterDecl = nullptr;
  if (setterImpl) {
    auto paramVarDecl = createNewValueParam(ctx, elementTy, dc);

    SmallVector<ParamDecl *> setterParams;
    if (!useAddress)
      setterParams.push_back(paramVarDecl);
    setterParams.append(bodyParams->begin(), bodyParams->end());

    auto setterParamList = ParameterList::create(ctx, setterParams);

    setterDecl = AccessorDecl::create(
        ctx, setterImpl->getLoc(), setterImpl->getLoc(),
        useAddress ? AccessorKind::MutableAddress : AccessorKind::Set,
        subscript,
        /*async*/ false, SourceLoc(),
        /*throws*/ false, SourceLoc(), /*ThrownType=*/TypeLoc(),
        setterParamList,
        useAddress ? elementTy->wrapInPointer(PTK_UnsafeMutablePointer)
                   : TupleType::getEmpty(ctx),
        dc);
    setterDecl->copyFormalAccessFrom(subscript);
    if (!useAddress)
      setterDecl->setImplicit();
    setterDecl->setIsDynamic(false);
    setterDecl->setIsTransparent(true);
    setterDecl->setBodySynthesizer(useAddress
                                       ? synthesizeUnwrappingAddressSetterBody
                                       : synthesizeUnwrappingSetterBody,
                                   setterImpl);

    if (setterImpl->isMutating()) {
      setterDecl->setSelfAccessKind(SelfAccessKind::Mutating);
      subscript->setIsSetterMutating(true);
    }
  }

  ClangImporter::Implementation::makeComputed(subscript, getterDecl,
                                              setterDecl);

  // Implicitly unwrap Optional types for T *operator[].
  ClangImporter::Implementation::recordImplicitUnwrapForDecl(
      subscript, getterImpl->isImplicitlyUnwrappedOptional());

  ImporterImpl.markMemberSynthesizedPerType(subscript);

  return subscript;
}

// MARK: C++ dereference operator

VarDecl *
SwiftDeclSynthesizer::makeDereferencedPointeeProperty(FuncDecl *getter,
                                                      FuncDecl *setter) {
  assert((getter || setter) &&
         "getter or setter required to generate a pointee property");
  auto &ctx = ImporterImpl.SwiftContext;
  FuncDecl *getterImpl = getter ? getter : setter;
  FuncDecl *setterImpl = setter;
  auto dc = getterImpl->getDeclContext();
  bool resultDependsOnSelf =
      ImporterImpl.returnsSelfDependentValue.contains(getterImpl);

  // Get the return type wrapped in `Unsafe(Mutable)Pointer<T>`.
  const auto rawElementTy = getterImpl->getResultInterfaceType();
  // Unwrap `T`. Use rawElementTy for return by value.
  const auto elementTy = rawElementTy->getAnyPointerElementType()
                             ? rawElementTy->getAnyPointerElementType()
                             : rawElementTy;
  // Use 'address' or 'mutableAddress' accessors for values returned indirectly
  // when they are non-copyable, when they are non-Escapable (a getter would
  // have to go through 'UnsafePointer.pointee', which requires an Escapable
  // pointee), or when they depend on 'self'. Such accessors, and getters of
  // non-copyable or 'self'-dependent values, are not implicit.
  auto elementTyInContext = dc->mapTypeIntoEnvironment(elementTy);
  bool isNoncopyable = elementTyInContext->isNoncopyable();
  bool isNonEscapable = !elementTyInContext->isEscapable();
  bool useAddress = rawElementTy->getAnyPointerElementType() &&
                    (isNoncopyable || isNonEscapable || resultDependsOnSelf);
  bool isImplicit = !(isNoncopyable || resultDependsOnSelf || useAddress);

  // Foreign references (e.g., FRT* or FRT&) are directly mapped to the FRT
  // class type rather than UnsafeMutablePointer<FRT>, and isn't something we
  // can synthesize a valid setter for.
  //
  // ty->isForeignReferenceType() implies !ty->getAnyPointerElementType().
  if (rawElementTy->isForeignReferenceType())
    setterImpl = nullptr;

  auto result = new (ctx)
      VarDecl(/*isStatic*/ false, VarDecl::Introducer::Var,
              getterImpl->getStartLoc(), ctx.getIdentifier("pointee"), dc);
  result->setInterfaceType(elementTy);
  result->copyFormalAccessFrom(getterImpl);

  AccessorDecl *getterDecl = AccessorDecl::create(
      ctx, getterImpl->getLoc(), getterImpl->getLoc(),
      useAddress ? AccessorKind::Address : AccessorKind::Get, result,
      /*async*/ false, SourceLoc(),
      /*throws*/ false, SourceLoc(), /*ThrownType=*/TypeLoc(),
      ParameterList::createEmpty(ctx),
      useAddress ? elementTy->wrapInPointer(PTK_UnsafePointer) : elementTy, dc);
  getterDecl->copyFormalAccessFrom(getterImpl);
  if (isImplicit)
    getterDecl->setImplicit();
  getterDecl->setIsDynamic(false);
  getterDecl->setIsTransparent(true);
  getterDecl->setBodySynthesizer(useAddress
                                     ? synthesizeUnwrappingAddressGetterBody
                                     : synthesizeUnwrappingGetterBody,
                                 getterImpl);
  ImporterImpl.recordForwardingSource(getterDecl, getterImpl);

  if (getterImpl->isMutating()) {
    getterDecl->setSelfAccessKind(SelfAccessKind::Mutating);
    result->setIsGetterMutating(true);
  } else {
    getterDecl->setSelfAccessKind(SelfAccessKind::NonMutating);
    result->setIsGetterMutating(false);
  }
  // Propagate @_addressableSelf to the new getter. We need to maintain the
  // ability to safely return inner pointers to 'this'.
  if (getterImpl->getAttrs().hasAttribute<AddressableSelfAttr>())
    getterDecl->addAttribute(new (ctx) AddressableSelfAttr(/*Implicit=*/true));

  AccessorDecl *setterDecl = nullptr;
  if (setterImpl) {
    auto paramVarDecl = createNewValueParam(ctx, elementTy, dc);

    auto setterParamList = useAddress
                               ? ParameterList::create(ctx, {})
                               : ParameterList::create(ctx, {paramVarDecl});

    setterDecl = AccessorDecl::create(
        ctx, setterImpl->getLoc(), setterImpl->getLoc(),
        useAddress ? AccessorKind::MutableAddress : AccessorKind::Set, result,
        /*async*/ false, SourceLoc(),
        /*throws*/ false, SourceLoc(), /*ThrownType=*/TypeLoc(),
        setterParamList,
        useAddress ? elementTy->wrapInPointer(PTK_UnsafeMutablePointer)
                   : TupleType::getEmpty(ctx),
        dc);
    setterDecl->copyFormalAccessFrom(setterImpl);
    if (isImplicit)
      setterDecl->setImplicit();
    setterDecl->setIsDynamic(false);
    setterDecl->setIsTransparent(true);
    setterDecl->setBodySynthesizer(useAddress
                                       ? synthesizeUnwrappingAddressSetterBody
                                       : synthesizeUnwrappingSetterBody,
                                   setterImpl);

    if (setterImpl->isMutating()) {
      setterDecl->setSelfAccessKind(SelfAccessKind::Mutating);
      result->setIsSetterMutating(true);
    } else {
      setterDecl->setSelfAccessKind(SelfAccessKind::NonMutating);
      result->setIsSetterMutating(false);
    }
  }

  ClangImporter::Implementation::makeComputed(result, getterDecl, setterDecl);
  return result;
}

// MARK: C++ increment operator

/// Synthesizer callback for a successor function.
///
/// \code
/// var __copy: Self
/// __copy = self
/// __copy.__operatorPlusPlus()
/// return __copy
/// \endcode
static std::pair<BraceStmt *, bool>
synthesizeSuccessorFuncBody(AbstractFunctionDecl *afd, void *context) {
  auto successorDecl = cast<FuncDecl>(afd);
  auto incrementImpl = static_cast<FuncDecl *>(context);

  ASTContext &ctx = successorDecl->getASTContext();
  auto emptyTupleTy = TupleType::getEmpty(ctx);
  auto returnTy = successorDecl->getResultInterfaceType();

  auto selfDecl = successorDecl->getImplicitSelfDecl();
  auto selfRefExpr = new (ctx) DeclRefExpr(selfDecl, DeclNameLoc(),
                                           /*implicit*/ true);
  selfRefExpr->setType(selfDecl->getInterfaceType());

  // Create a `__copy` variable.
  VarDecl *copyDecl = nullptr;
  PatternBindingDecl *patternDecl = nullptr;
  std::tie(copyDecl, patternDecl) = SwiftDeclSynthesizer::createVarWithPattern(
      successorDecl, ctx.getIdentifier("__copy"), returnTy,
      VarDecl::Introducer::Var,
      /*isImplicit*/ true, successorDecl->getFormalAccess(),
      successorDecl->getFormalAccess());

  auto copyRefLValueExpr = new (ctx) DeclRefExpr(copyDecl, DeclNameLoc(),
                                                 /*implicit*/ true);
  copyRefLValueExpr->setType(LValueType::get(copyDecl->getInterfaceType()));

  // Copy `self` to `__copy`.
  auto copyAssignExpr = new (ctx) AssignExpr(copyRefLValueExpr, SourceLoc(),
                                             selfRefExpr, /*implicit*/ true);
  copyAssignExpr->setType(emptyTupleTy);

  // Call `operator++`.
  auto incrementExpr = createAccessorImplCallExpr(
      incrementImpl, Argument::implicitInOut(ctx, copyRefLValueExpr), {});

  auto copyRefRValueExpr = new (ctx) DeclRefExpr(copyDecl, DeclNameLoc(),
                                                 /*implicit*/ true);
  copyRefRValueExpr->setType(copyDecl->getInterfaceType());

  auto *returnStmt = ReturnStmt::createImplicit(ctx, copyRefRValueExpr);

  auto body = BraceStmt::create(ctx, SourceLoc(),
                                {
                                    copyDecl,
                                    patternDecl,
                                    copyAssignExpr,
                                    incrementExpr,
                                    returnStmt,
                                },
                                SourceLoc());
  return {body, /*isTypeChecked*/ true};
}

FuncDecl *SwiftDeclSynthesizer::makeSuccessorFunc(FuncDecl *incrementFunc) {
  auto &ctx = ImporterImpl.SwiftContext;
  auto dc = incrementFunc->getDeclContext();

  auto returnTy = incrementFunc->getImplicitSelfDecl()->getInterfaceType();

  auto nameId = ctx.getIdentifier("successor");
  auto *params = ParameterList::createEmpty(ctx);
  DeclName name(ctx, DeclBaseName(nameId), params);

  auto result = FuncDecl::createImplicit(
      ctx, StaticSpellingKind::None, name, SourceLoc(),
      /*Async*/ false, /*Throws*/ false, /*ThrownType=*/Type(),
      /*GenericParams*/ nullptr, params, returnTy, dc, /*isSynthesized=*/true);

  result->copyFormalAccessFrom(incrementFunc);
  result->setIsDynamic(false);
  result->setBodySynthesizer(synthesizeSuccessorFuncBody, incrementFunc);

  return result;
}

// MARK: use std::hash<> to conform to Hashable

/// delayed body synthesizer for hash(into:)
///
/// \code
/// hasher.combine(std::hash<T>.init()(self))
/// \endcode
static std::pair<BraceStmt *, bool>
synthesizeHashFuncBody(AbstractFunctionDecl *afd, void *context) {
  auto hashFunc = cast<FuncDecl>(afd);
  auto stdHash = static_cast<StructDecl *>(context);

  ASTContext &ctx = hashFunc->getASTContext();

  // lookup init() for std::hash<T>
  auto stdHashType =
      TypeExpr::createImplicit(stdHash->getDeclaredInterfaceType(), ctx);
  DeclName initName = DeclName(DeclBaseName::createConstructor());

  ConstructorDecl *init = nullptr;
  for (auto found : stdHash->lookupDirect(initName)) {
    init = dyn_cast<ConstructorDecl>(found);
    if (init && init->getDeclContext() == stdHash &&
        init->getParameters()->size() == 0)
      break;
  }
  ASSERT(init && "cannot find init in Swift context for std::hash<T>");

  // init: (std::hash<T>.Type) -> () -> std::hash<T>
  auto initTy = init->getInterfaceType();
  auto initRef = new (ctx) DeclRefExpr(init, DeclNameLoc(), /*Implicit=*/true,
                                       AccessSemantics::Ordinary, initTy);

  // std::hash<T>.init: () -> std::hash<T>
  initTy = initTy->castTo<FunctionType>()->getResult();
  auto stdHashInitRef = DotSyntaxCallExpr::create(
      ctx, initRef, SourceLoc(), Argument::unlabeled(stdHashType), initTy);

  // std::hash<T>.init(): std::hash<T>
  initTy = initTy->castTo<FunctionType>()->getResult();
  auto instRef = CallExpr::createImplicitEmpty(ctx, stdHashInitRef);
  instRef->setType(initTy);

  // self: Self
  auto selfDecl = hashFunc->getImplicitSelfDecl();
  auto selfRefExpr = new (ctx) DeclRefExpr(selfDecl, DeclNameLoc(),
                                           /*implicit*/ true);
  selfRefExpr->setType(selfDecl->getInterfaceType());

  // std::hash<T>.init()(self): Int
  auto *stdHashArgs = ArgumentList::forImplicitUnlabeled(ctx, {selfRefExpr});
  auto stdHashExpr = CallExpr::createImplicit(ctx, instRef, stdHashArgs);
  stdHashExpr->setType(ctx.getIntType());

  // hasher: Hasher
  auto hasherParam = hashFunc->getParameters()->get(0);
  Expr *hasherRef = new (ctx) DeclRefExpr(ConcreteDeclRef(hasherParam),
                                          DeclNameLoc(), /*implicit*/ true);
  hasherRef->setType(hasherParam->getInterfaceType());

  // hasher.combine(_:): (Int) -> ()
  auto *combineRef =
      UnresolvedDotExpr::createImplicit(ctx, hasherRef, ctx.Id_combine);

  // hasher.combine(hashable)
  auto *hasherArgs = ArgumentList::forImplicitUnlabeled(ctx, {stdHashExpr});
  auto *hasherCall = CallExpr::createImplicit(ctx, combineRef, hasherArgs);
  hasherCall->setType(TupleType::getEmpty(ctx));
  auto body = BraceStmt::create(ctx, SourceLoc(), {hasherCall}, SourceLoc());

  return {body, /*isTypeChecked*/ false};
}

FuncDecl *SwiftDeclSynthesizer::makeHashFunc(NominalTypeDecl *decl,
                                             StructDecl *stdHash) {
  auto &ctx = ImporterImpl.SwiftContext;

  auto hasherDecl = ctx.getHasherDecl();
  Type hasherType = hasherDecl->getDeclaredInterfaceType();

  // Params: self (implicit), into: hasher
  auto *hasherParamDecl = new (ctx) ParamDecl(
      SourceLoc(), SourceLoc(), ctx.Id_into, SourceLoc(), ctx.Id_hasher, decl);
  hasherParamDecl->setSpecifier(ParamSpecifier::InOut);
  hasherParamDecl->setInterfaceType(hasherType);
  hasherParamDecl->setImplicit();

  ParameterList *params = ParameterList::createWithoutLoc(hasherParamDecl);

  // Return type: ()
  auto returnType = TupleType::getEmpty(ctx);

  // func hash(into hasher: inout Hasher) -> ()
  DeclName name(ctx, ctx.Id_hash, params);
  auto *const hashFunc = FuncDecl::createImplicit(
      ctx, StaticSpellingKind::None, name, /*NameLoc=*/SourceLoc(),
      /*Async=*/false,
      /*Throws=*/false, /*ThrownType=*/Type(),
      /*GenericParams=*/nullptr, params, returnType, decl);
  hashFunc->setSynthesized();
  hashFunc->setAccess(decl->getEffectiveAccess());
  hashFunc->setBodySynthesizer(synthesizeHashFuncBody, stdHash);

  return hashFunc;
}

// MARK: C++ arithmetic operators

static std::pair<BraceStmt *, bool>
synthesizeOperatorMethodBody(AbstractFunctionDecl *afd, void *context) {
  ASTContext &ctx = afd->getASTContext();

  auto funcDecl = cast<FuncDecl>(afd);
  auto methodDecl =
      static_cast<FuncDecl *>(context); /* Swift version of CXXMethod */

  SmallVector<Argument, 8> forwardingArgs;

  // We start from +1 since the first param is our lhs. All other params are
  // forwarded
  for (auto *param : llvm::drop_begin(funcDecl->getParameters()->getArray())) {
    auto isInOut = param->isInOut();
    auto paramTy = param->getTypeInContext();
    Expr *paramRefExpr =
        new (ctx) DeclRefExpr(param, DeclNameLoc(), /*Implicit*/ true);
    paramRefExpr->setType(isInOut ? LValueType::get(paramTy) : paramTy);

    auto arg = isInOut ? Argument::implicitInOut(ctx, paramRefExpr)
                       : Argument::unlabeled(paramRefExpr);
    forwardingArgs.push_back(arg);
  }

  auto methodExpr =
      new (ctx) DeclRefExpr(methodDecl, DeclNameLoc(), /*implicit*/ true);
  methodExpr->setType(methodDecl->getInterfaceType());

  // Lhs parameter
  auto baseParam = funcDecl->getParameters()->front();
  auto baseParamTy = baseParam->getTypeInContext();
  auto baseIsInOut = baseParam->isInOut();

  Expr *baseExpr =
      new (ctx) DeclRefExpr(baseParam, DeclNameLoc(), /*implicit*/ true);
  baseExpr->setType(baseIsInOut ? LValueType::get(baseParamTy) : baseParamTy);

  auto baseArg = baseIsInOut ? Argument::implicitInOut(ctx, baseExpr)
                             : Argument::unlabeled(baseExpr);
  auto dotCallExpr =
      DotSyntaxCallExpr::create(ctx, methodExpr, SourceLoc(), baseArg);
  dotCallExpr->setType(methodDecl->getMethodInterfaceType());
  dotCallExpr->setThrows(nullptr);

  auto *argList = ArgumentList::createImplicit(ctx, forwardingArgs);
  auto callExpr = CallExpr::createImplicit(ctx, dotCallExpr, argList);
  callExpr->setType(funcDecl->getResultInterfaceType());
  callExpr->setThrows(nullptr);

  return createSingleReturnBody(ctx, callExpr);
}

static std::tuple<const clang::CXXRecordDecl *, const clang::CXXRecordDecl *,
                  const clang::CXXMethodDecl *, uint8_t>
getCacheKeyForSynthesizeCXXForwardingMethod(
    const clang::CXXRecordDecl *derivedClass,
    const clang::CXXRecordDecl *baseClass, const clang::CXXMethodDecl *method,
    ForwardingMethodKind forwardingMethodKind,
    ReferenceReturnTypeBehaviorForBaseMethodSynthesis
        referenceReturnTypeBehavior,
    bool forceConstQualifier) {
  uint8_t flags = forceConstQualifier ? 1 : 0;

  switch (forwardingMethodKind) {
  case ForwardingMethodKind::Base:
    break;
  case ForwardingMethodKind::Virtual:
    flags |= 1 << 1;
    break;
  }

  switch (referenceReturnTypeBehavior) {
  case ReferenceReturnTypeBehaviorForBaseMethodSynthesis::KeepReference:
    break;
  case ReferenceReturnTypeBehaviorForBaseMethodSynthesis::RemoveReference:
    flags |= 1 << 2;
    break;
  case ReferenceReturnTypeBehaviorForBaseMethodSynthesis::
      RemoveReferenceIfPointer:
    flags |= 1 << 3;
    break;
  }

  return {derivedClass, baseClass, method, flags};
}

clang::CXXMethodDecl *SwiftDeclSynthesizer::synthesizeCXXForwardingMethod(
    const clang::CXXRecordDecl *derivedClass,
    const clang::CXXRecordDecl *baseClass, const clang::CXXMethodDecl *method,
    ForwardingMethodKind forwardingMethodKind,
    ReferenceReturnTypeBehaviorForBaseMethodSynthesis
        referenceReturnTypeBehavior,
    bool forceConstQualifier) {

  auto &clangCtx = ImporterImpl.getClangASTContext();
  auto &clangSema = ImporterImpl.getClangSema();
  assert(!method->isStatic() ||
         method->getNameInfo().getName().getCXXOverloadedOperator() ==
             clang::OO_Call);

  auto &cacheEntry = ImporterImpl.synthesizedForwardingMethods
      [getCacheKeyForSynthesizeCXXForwardingMethod(
          derivedClass, baseClass, method, forwardingMethodKind,
          referenceReturnTypeBehavior, forceConstQualifier)];
  if (cacheEntry)
    return cacheEntry;

  // Create a new method in the derived class that calls the base method.
  clang::DeclarationName name = method->getNameInfo().getName();
  std::string newName;
  llvm::raw_string_ostream os(newName);
  bool useExistingName = false;
  if (name.isIdentifier()) {
    os << (forwardingMethodKind == ForwardingMethodKind::Virtual
               ? "__synthesizedVirtualCall_"
               : "__synthesizedBaseCall_")
       << name.getAsIdentifierInfo()->getName();
  } else {
    switch (auto op = name.getCXXOverloadedOperator()) {
      case clang::OO_Subscript:
        os << (forwardingMethodKind == ForwardingMethodKind::Virtual
                 ? "__synthesizedVirtualCall_operatorSubscript"
                 : "__synthesizedBaseCall_operatorSubscript");
        if (forceConstQualifier)
          os << "C";
        break;

      case clang::OO_Star:
        os << (forwardingMethodKind == ForwardingMethodKind::Virtual
                 ? "__synthesizedVirtualCall_operatorStar"
                 : "__synthesizedBaseCall_operatorStar");
        if (forceConstQualifier)
          os << "C";
        break;

      case clang::OO_Call:
        assert(forwardingMethodKind != ForwardingMethodKind::Virtual);
        os << "__synthesizedBaseCall_operatorCall";
        if (forceConstQualifier)
          os << "C";
        break;

      case clang::OO_Plus:
      case clang::OO_Minus:
      case clang::OO_Slash:
      case clang::OO_PlusEqual:
      case clang::OO_MinusEqual:
      case clang::OO_StarEqual:
      case clang::OO_SlashEqual:
      case clang::OO_Percent:
      case clang::OO_Caret:
      case clang::OO_Amp:
      case clang::OO_Pipe:
      case clang::OO_Tilde:
      case clang::OO_Exclaim:
      case clang::OO_Less:
      case clang::OO_Greater:
      case clang::OO_LessLess:
      case clang::OO_GreaterGreater:
      case clang::OO_EqualEqual:
      case clang::OO_PlusPlus:
      case clang::OO_ExclaimEqual:
      case clang::OO_LessEqual:
      case clang::OO_GreaterEqual:
      case clang::OO_AmpAmp:
      case clang::OO_PipePipe:
        os << importer::getOperatorName(ImporterImpl.SwiftContext, op).str();
        break;

      default:
        useExistingName = true;
        break;
    }
  }

  if (!useExistingName) {
    // The created method is inside the derived class already. If that's
    // different from the base class, also include the base class in the
    // mangling to keep this separate from other similar functions cloned from
    // other base classes.
    if (derivedClass != baseClass) {
      os << "_";
      std::unique_ptr<clang::ItaniumMangleContext> mangler{
          clang::ItaniumMangleContext::create(clangCtx, clangCtx.getDiagnostics())};
      auto derivedType = clangCtx.getCanonicalTagType(baseClass);
      mangler->mangleCanonicalTypeName(derivedType, os);
    }

    name = clang::DeclarationName(
        &ImporterImpl.getClangPreprocessor().getIdentifierTable().get(
            os.str()));
  }

  auto methodType = method->getType();
  // Check if we need to drop the reference from the return type
  // of the new method. This is needed when a synthesized `operator []`
  // derived-to-base call is invoked from Swift's subscript getter.
  if (referenceReturnTypeBehavior !=
      ReferenceReturnTypeBehaviorForBaseMethodSynthesis::KeepReference) {
    if (const auto *fpt = methodType->getAs<clang::FunctionProtoType>()) {
      auto retType = fpt->getReturnType();
      if (retType->isReferenceType() &&
          (referenceReturnTypeBehavior ==
               ReferenceReturnTypeBehaviorForBaseMethodSynthesis::
                   RemoveReference ||
           (referenceReturnTypeBehavior ==
                ReferenceReturnTypeBehaviorForBaseMethodSynthesis::
                    RemoveReferenceIfPointer &&
            retType->getPointeeType()->isPointerType()))) {
        methodType = clangCtx.getFunctionType(retType->getPointeeType(),
                                              fpt->getParamTypes(),
                                              fpt->getExtProtoInfo());
      }
    }
  }
  // Check if this method requires an additional `const` qualifier.
  // This might needed when a non-const synthesized `operator []`
  // derived-to-base call is invoked from Swift's subscript getter.
  bool castThisToNonConstThis = false;
  if (forceConstQualifier) {
    if (const auto *fpt = methodType->getAs<clang::FunctionProtoType>()) {
      auto info = fpt->getExtProtoInfo();
      if (!info.TypeQuals.hasConst()) {
        info.TypeQuals.addConst();
        castThisToNonConstThis = true;
        methodType = clangCtx.getFunctionType(fpt->getReturnType(),
                                              fpt->getParamTypes(), info);
      }
    }
  }
  auto newMethod = clang::CXXMethodDecl::Create(
      clangCtx, const_cast<clang::CXXRecordDecl *>(derivedClass),
      method->getSourceRange().getBegin(),
      clang::DeclarationNameInfo(name, clang::SourceLocation()), methodType,
      method->getTypeSourceInfo(),
      method->isStatic() ? clang::SC_None : method->getStorageClass(),
      method->UsesFPIntrin(), /*isInline=*/true, method->getConstexprKind(),
      method->getSourceRange().getEnd());
  newMethod->setImplicit();
  newMethod->setImplicitlyInline();
  newMethod->setAccess(clang::AccessSpecifier::AS_public);
  newMethod->addAttr(clang::NoDebugAttr::CreateImplicit(clangCtx));
  if (method->hasAttr<clang::CFReturnsRetainedAttr>()) {
    // Return an FRT field at +1 if the base method also follows this
    // convention.
    newMethod->addAttr(clang::CFReturnsRetainedAttr::CreateImplicit(clangCtx));
  }
  if (auto swiftNameAttr = method->getAttr<clang::SwiftNameAttr>())
    newMethod->addAttr(swiftNameAttr->clone(clangCtx));
  for (auto swiftAttr : method->specific_attrs<clang::SwiftAttrAttr>())
    newMethod->addAttr(swiftAttr->clone(clangCtx));
  if (auto attr = method->getAttr<clang::OSReturnsRetainedAttr>())
    newMethod->addAttr(attr->clone(clangCtx));
  if (auto attr = method->getAttr<clang::OSReturnsNotRetainedAttr>())
    newMethod->addAttr(attr->clone(clangCtx));
  if (auto attr = method->getAttr<clang::CFReturnsNotRetainedAttr>())
    newMethod->addAttr(attr->clone(clangCtx));
  if (auto attr = method->getAttr<clang::NSReturnsRetainedAttr>())
    newMethod->addAttr(attr->clone(clangCtx));
  if (auto attr = method->getAttr<clang::NSReturnsNotRetainedAttr>())
    newMethod->addAttr(attr->clone(clangCtx));
  if (auto attr = method->getAttr<clang::CFAuditedTransferAttr>())
    newMethod->addAttr(attr->clone(clangCtx));
  if (auto attr = method->getAttr<clang::CFUnknownTransferAttr>())
    newMethod->addAttr(attr->clone(clangCtx));
  if (auto attr = method->getAttr<clang::OSConsumesThisAttr>())
    newMethod->addAttr(attr->clone(clangCtx));

  llvm::SmallVector<clang::ParmVarDecl *, 4> params;
  for (auto *param : method->parameters()) {
    auto *newParam = clang::ParmVarDecl::Create(
        clangCtx, newMethod, param->getSourceRange().getBegin(),
        param->getLocation(), param->getIdentifier(), param->getType(),
        param->getTypeSourceInfo(), param->getStorageClass(),
        /*DefExpr=*/nullptr);
    // The forwarding method is imported in its own right, so carry over the
    // annotations that tell Swift what a parameter's lifetime means, alongside
    // the method-level ones copied above. Without them the importer infers a
    // dependency for the forwarding method instead of using the one written in
    // C++, which need not be the same. Annotations on the implicit object
    // parameter need no copying: they are part of 'methodType'.
    if (auto *attr = param->getAttr<clang::LifetimeBoundAttr>())
      newParam->addAttr(attr->clone(clangCtx));
    for (auto *attr : param->specific_attrs<clang::LifetimeCaptureByAttr>())
      newParam->addAttr(attr->clone(clangCtx));
    if (auto *attr = param->getAttr<clang::NoEscapeAttr>())
      newParam->addAttr(attr->clone(clangCtx));
    for (auto *attr : param->specific_attrs<clang::SwiftAttrAttr>())
      newParam->addAttr(attr->clone(clangCtx));
    if (auto *attr = param->getAttr<clang::CFConsumedAttr>())
      newParam->addAttr(attr->clone(clangCtx));
    if (auto *attr = param->getAttr<clang::NSConsumedAttr>())
      newParam->addAttr(attr->clone(clangCtx));
    if (auto *attr = param->getAttr<clang::OSConsumedAttr>())
      newParam->addAttr(attr->clone(clangCtx));
    params.push_back(newParam);
  }
  newMethod->setParams(params);

  clang::Sema::SynthesizedFunctionScope scope(clangSema, newMethod);

  // Create a new Clang diagnostic pool to capture any diagnostics
  // emitted during the construction of the method.
  clang::sema::DelayedDiagnosticPool diagPool{
      clangSema.DelayedDiagnostics.getCurrentPool()};
  auto diagState = clangSema.DelayedDiagnostics.push(diagPool);

  // Construct the method's body.
  clang::Expr *thisExpr = clang::CXXThisExpr::Create(
      clangCtx, clang::SourceLocation(), newMethod->getThisType(),
      /*IsImplicit=*/false);
  if (castThisToNonConstThis) {
    auto baseClassPtr =
        clangCtx.getPointerType(clangCtx.getCanonicalTagType(derivedClass));
    clang::CastKind Kind;
    clang::CXXCastPath Path;
    clangSema.CheckPointerConversion(thisExpr, baseClassPtr, Kind, Path,
                                     /*IgnoreBaseAccess=*/false,
                                     /*Diagnose=*/true);
    auto conv = clangSema.ImpCastExprToType(thisExpr, baseClassPtr, Kind,
                                            clang::VK_PRValue, &Path);
    if (!conv.isUsable())
      return nullptr;
    thisExpr = conv.get();
  }

  auto memberExprTy =
      (method->isStatic() && method->getOverloadedOperator() ==
                                 clang::OverloadedOperatorKind::OO_Call)
          ? method->getType()
          : clangCtx.BoundMemberTy;
  auto memberExpr = clangSema.BuildMemberExpr(
      thisExpr, /*isArrow=*/true, clang::SourceLocation(),
      clang::NestedNameSpecifierLoc(), clang::SourceLocation(),
      const_cast<clang::CXXMethodDecl *>(method),
      clang::DeclAccessPair::make(const_cast<clang::CXXMethodDecl *>(method),
                                  clang::AS_public),
      /*HadMultipleCandidates=*/false, method->getNameInfo(),
      memberExprTy, clang::VK_PRValue, clang::OK_Ordinary);
  auto args = buildClangForwardingArgs(clangCtx, clangSema,
                                       newMethod->parameters(), ImporterImpl);
  auto memberCall = clangSema.BuildCallExpr(
      nullptr, memberExpr, clang::SourceLocation(), args,
      clang::SourceLocation());
  if (!memberCall.isUsable())
    return nullptr;
  auto returnStmt =
      clangSema.BuildReturnStmt(clang::SourceLocation(), memberCall.get())
          .get();

  // Check if there were any Clang errors during the construction
  // of the method body.
  clangSema.DelayedDiagnostics.popWithoutEmitting(diagState);
  if (!diagPool.empty())
    return nullptr;

  newMethod->setBody(returnStmt);
  cacheEntry = newMethod;
  return newMethod;
}

FuncDecl *
SwiftDeclSynthesizer::makeOperator(FuncDecl *operatorMethod,
                                   clang::OverloadedOperatorKind opKind) {
  assert(opKind != clang::OverloadedOperatorKind::OO_None &&
         "expected a C++ operator");

  auto &ctx = ImporterImpl.SwiftContext;
  auto opName = clang::getOperatorSpelling(opKind);
  auto paramList = operatorMethod->getParameters();
  auto genericParamList = operatorMethod->getGenericParams();

  auto opId = ctx.getIdentifier(opName);

  auto parentCtx = operatorMethod->getDeclContext();

  auto lhsParam =
      new (ctx) ParamDecl(SourceLoc(), SourceLoc(), Identifier(), SourceLoc(),
                          ctx.getIdentifier("lhs"), parentCtx);

  lhsParam->setInterfaceType(
      operatorMethod->getDeclContext()->getSelfInterfaceType());

  if (operatorMethod->isMutating()) {
    // This implicitly makes the parameter indirect.
    lhsParam->setSpecifier(ParamSpecifier::InOut);
  } else {
    lhsParam->setSpecifier(ParamSpecifier::Default);
  }

  SmallVector<ParamDecl *, 4> newParams;
  newParams.push_back(lhsParam);

  for (auto param : *paramList)
    newParams.push_back(cloneParamForForwarding(ctx, param, "other"));

  auto oldArgNames = operatorMethod->getName().getArgumentNames();
  SmallVector<Identifier, 4> newArgNames;
  newArgNames.emplace_back();
  llvm::append_range(newArgNames, oldArgNames);

  auto opDeclName =
      DeclName(ctx, opId, {newArgNames.begin(), newArgNames.end()});

  auto topLevelStaticFuncDecl = FuncDecl::createImplicit(
      ctx, StaticSpellingKind::None, opDeclName, SourceLoc(),
      /*Async*/ false, /*Throws*/ false, /*ThrownType=*/Type(),
      genericParamList, ParameterList::create(ctx, newParams),
      operatorMethod->getResultInterfaceType(), parentCtx,
      /*isSynthesized=*/true);

  topLevelStaticFuncDecl->copyFormalAccessFrom(operatorMethod);
  topLevelStaticFuncDecl->setIsDynamic(false);
  topLevelStaticFuncDecl->setStatic();
  topLevelStaticFuncDecl->setBodySynthesizer(synthesizeOperatorMethodBody,
                                             operatorMethod);
  ImporterImpl.recordForwardingSource(topLevelStaticFuncDecl, operatorMethod);

  // If this is a unary prefix operator (e.g. `!`), add a `prefix` attribute.
  size_t numParams = operatorMethod->getParameters()->size();
  if (numParams == 0 || (operatorMethod->isStatic() && numParams == 1)) {
    topLevelStaticFuncDecl->addAttribute(new (ctx) PrefixAttr(SourceLoc()));
  }

  return topLevelStaticFuncDecl;
}

// MARK: C++ virtual methods

FuncDecl *SwiftDeclSynthesizer::makeVirtualMethod(
    const clang::CXXMethodDecl *clangMethodDecl, StringRef swiftName) {
  auto clangDC = clangMethodDecl->getParent();

  assert(!clangMethodDecl->isStatic() &&
         "C++ virtual functions cannot be static");

  auto newMethod = synthesizeCXXForwardingMethod(
      clangDC, clangDC, clangMethodDecl, ForwardingMethodKind::Virtual,
      ReferenceReturnTypeBehaviorForBaseMethodSynthesis::KeepReference,
      /*forceConstQualifier*/ false);

  constexpr llvm::StringLiteral initName = "init";
  llvm::SmallString<64> backtickedSwiftName;
  if (swiftName == initName || swiftName.starts_with("init(")) {
    backtickedSwiftName = "`init`";
    backtickedSwiftName += swiftName.drop_front(initName.size());
    swiftName = backtickedSwiftName;
  }

  // If the override has a swift_name different from the base
  // method, we ignore the swift_name attribute and instead use the base method's name.
  // In this case, swiftName holds the correct derived method name obtained through NameImporter
  if (clangMethodDecl->size_overridden_methods() > 0) {
    if (auto oldSwiftNameAttr = newMethod->getAttr<clang::SwiftNameAttr>()) {
      auto oldSwiftName = oldSwiftNameAttr->getName();
      
      if (swiftName != oldSwiftName) {
        ImporterImpl.diagnose(HeaderLoc(oldSwiftNameAttr->getLoc()),
                              diag::swift_name_attr_ignored,
                              oldSwiftName);
        oldSwiftNameAttr->setName(newMethod->getASTContext(), swiftName);
      }
    } else {
      newMethod->addAttr(clang::SwiftNameAttr::CreateImplicit(
          newMethod->getASTContext(), swiftName));
    }
  }

  auto result = dyn_cast_or_null<FuncDecl>(
      ImporterImpl.importDecl(newMethod, ImporterImpl.CurrentVersion));
  return result;
}

// MARK: C++ operators

FuncDecl *SwiftDeclSynthesizer::makeInstanceToStaticOperatorCallMethod(
    const clang::CXXMethodDecl *clangMethodDecl, CArrayProjection projection) {
  auto clangDC = clangMethodDecl->getParent();

  assert(clangMethodDecl->isStatic() && "Expected a static operator");

  auto newMethod = synthesizeCXXForwardingMethod(
      clangDC, clangDC, clangMethodDecl, ForwardingMethodKind::Base,
      ReferenceReturnTypeBehaviorForBaseMethodSynthesis::KeepReference,
      /*forceConstQualifier*/ true);
  if (!newMethod)
    return nullptr;

  if (!newMethod->hasAttr<clang::SwiftNameAttr>())
    newMethod->addAttr(clang::SwiftNameAttr::CreateImplicit(
        clangMethodDecl->getASTContext(), "callAsFunction"));

  auto result = dyn_cast_or_null<FuncDecl>(
      ImporterImpl.importDecl(newMethod, ImporterImpl.CurrentVersion));
  return getDeclForCArrayProjection(result, projection);
}

// MARK: C++ properties

static std::pair<BraceStmt *, bool>
synthesizeComputedGetterFromCXXMethod(AbstractFunctionDecl *afd,
                                      void *context) {
  auto accessor = cast<AccessorDecl>(afd);
  auto method = static_cast<FuncDecl *>(context);

  auto selfArg = createSelfArg(accessor);

  auto *getterImplCallExpr = createAccessorImplCallExpr(method, selfArg, {});
  auto &ctx = method->getASTContext();
  return createSingleReturnBody(ctx, getterImplCallExpr);
}

static std::pair<BraceStmt *, bool>
synthesizeComputedSetterFromCXXMethod(AbstractFunctionDecl *afd,
                                      void *context) {
  auto setterDecl = cast<AccessorDecl>(afd);
  auto setterImpl = static_cast<FuncDecl *>(context);

  auto selfArg = createSelfArg(setterDecl);
  DeclRefExpr *valueParamRefExpr = createParamRefExpr(setterDecl, 0);

  auto *getterImplCallExpr =
      createAccessorImplCallExpr(setterImpl, selfArg, {valueParamRefExpr});

  auto body = BraceStmt::create(setterImpl->getASTContext(), SourceLoc(),
                                {getterImplCallExpr}, SourceLoc());
  return {body, /*isTypeChecked*/ true};
}

VarDecl *
SwiftDeclSynthesizer::makeComputedPropertyFromCXXMethods(FuncDecl *getter,
                                                         FuncDecl *setter) {
  auto &ctx = ImporterImpl.SwiftContext;
  auto dc = getter->getDeclContext();

  assert(isa<clang::CXXMethodDecl>(getter->getClangDecl()) &&
         (!setter || isa<clang::CXXMethodDecl>(setter->getClangDecl())) &&
         "Functions passed to makeProperty must be imported C++ method decls.");

  CXXMethodBridging bridgingInfo(
      cast<clang::CXXMethodDecl>(getter->getClangDecl()));
  assert(bridgingInfo.classify() == CXXMethodBridging::Kind::getter);

  auto importedName = bridgingInfo.importNameAsCamelCaseName();
  auto result =
      new (ctx) VarDecl(false, VarDecl::Introducer::Var, getter->getStartLoc(),
                        ctx.getIdentifier(importedName), dc);
  result->setInterfaceType(getter->getResultInterfaceType());
  result->copyFormalAccessFrom(getter);
  result->setImplInfo(StorageImplInfo::getMutableComputed());

  AccessorDecl *getterDecl = AccessorDecl::create(
      ctx, getter->getLoc(), getter->getLoc(), AccessorKind::Get, result,
      /*async*/ false, SourceLoc(),
      /*throws*/ false, SourceLoc(), /*ThrownType=*/TypeLoc(),
      ParameterList::createEmpty(ctx),
      getter->getResultInterfaceType(), dc);
  getterDecl->copyFormalAccessFrom(getter);
  getterDecl->setImplicit();
  getterDecl->setIsDynamic(false);
  getterDecl->setIsTransparent(true);
  getterDecl->setBodySynthesizer(synthesizeComputedGetterFromCXXMethod, getter);
  ImporterImpl.recordForwardingSource(getterDecl, getter);
  if (getter->isMutating()) {
    getterDecl->setSelfAccessKind(SelfAccessKind::Mutating);
    result->setIsGetterMutating(true);
  }

  AccessorDecl *setterDecl = nullptr;
  if (setter) {
    auto paramVarDecl =
        createNewValueParam(ctx, getter->getResultInterfaceType(), dc);

    auto setterParamList = ParameterList::create(ctx, {paramVarDecl});

    setterDecl = AccessorDecl::create(
        ctx, setter->getLoc(), setter->getLoc(), AccessorKind::Set, result,
        /*async*/ false, SourceLoc(),
        /*throws*/ false, SourceLoc(), /*thrownType*/ TypeLoc(),
        setterParamList, setter->getResultInterfaceType(), dc);
    setterDecl->copyFormalAccessFrom(setter);
    setterDecl->setImplicit();
    setterDecl->setIsDynamic(false);
    setterDecl->setIsTransparent(true);
    setterDecl->setBodySynthesizer(synthesizeComputedSetterFromCXXMethod,
                                   setter);

    if (setter->isMutating()) {
      setterDecl->setSelfAccessKind(SelfAccessKind::Mutating);
      result->setIsSetterMutating(true);
    } else {
      setterDecl->setSelfAccessKind(SelfAccessKind::NonMutating);
      result->setIsSetterMutating(false);
    }
  }

  ClangImporter::Implementation::makeComputed(result, getterDecl, setterDecl);

  return result;
}

static std::pair<BraceStmt *, bool>
synthesizeDefaultArgumentBody(AbstractFunctionDecl *afd, void *context) {
  auto funcDecl = cast<FuncDecl>(afd);
  auto clangParam = static_cast<const clang::ParmVarDecl *>(context);
  auto clangFuncDecl = cast<clang::FunctionDecl>(clangParam->getDeclContext());

  ASTContext &ctx = funcDecl->getASTContext();
  clang::ASTContext &clangCtx = clangParam->getASTContext();
  clang::Sema &clangSema = ctx.getClangModuleLoader()->getClangSema();

  auto clangDeclName = clang::DeclarationName(
      &clangCtx.Idents.get(("__cxx" + funcDecl->getNameStr()).str()));
  auto clangDeclContext = clangCtx.getTranslationUnitDecl();

  // The following also instantiates the default argument if needed.
  auto defaultArgCallExpr = clangSema.BuildCXXDefaultArgExpr(
      clang::SourceLocation(), const_cast<clang::FunctionDecl *>(clangFuncDecl),
      const_cast<clang::ParmVarDecl *>(clangParam));
  if (!defaultArgCallExpr.isUsable())
    return {nullptr, /*isTypeChecked=*/true};

  // The following requires the default argument to be instantiated.
  clang::QualType clangParamTy = clangParam->getDefaultArg()->getType();
  clang::QualType funcTy = clangCtx.getFunctionType(
      clangParamTy, {}, clang::FunctionProtoType::ExtProtoInfo());

  // Synthesize `return {default expr};`.
  auto defaultArgReturnStmt =
      createClangReturnStmt(clangCtx, defaultArgCallExpr.get());

  // Synthesize `ParamTy __cxx__defaultArg_XYZ() { return {default expr}; }`.
  auto defaultArgFuncDecl =
      createClangFunctionDecl(clangCtx, clangDeclContext, clangDeclName, funcTy);
  defaultArgFuncDecl->setAccess(clang::AccessSpecifier::AS_public);
  defaultArgFuncDecl->setBody(defaultArgReturnStmt);

  ctx.getClangModuleLoader()->registerSynthesizedClangDecl(defaultArgFuncDecl,
                                                           defaultArgFuncDecl);

  // Import `func __cxx__defaultArg_XYZ() -> ParamTY` into Swift.
  auto defaultArgGenerator = dyn_cast_or_null<FuncDecl>(
      ctx.getClangModuleLoader()->importDeclDirectly(defaultArgFuncDecl));
  if (!defaultArgGenerator)
    return {nullptr, /*isTypeChecked=*/true};

  auto defaultArgGeneratorRef = new (ctx) DeclRefExpr(
      ConcreteDeclRef(defaultArgGenerator), DeclNameLoc(), /*Implicit=*/true);
  defaultArgGeneratorRef->setType(defaultArgGenerator->getInterfaceType());

  // Synthesize a call to `__cxx__defaultArg_XYZ()`.
  auto initCall = CallExpr::createImplicit(
      ctx, defaultArgGeneratorRef, ArgumentList::createImplicit(ctx, {}));
  initCall->setType(defaultArgGenerator->getResultInterfaceType());
  initCall->setThrows(nullptr);

  // Synthesize `return __cxx__defaultArg_XYZ()`.
  return createSingleReturnBody(ctx, initCall);
}

CallExpr *
SwiftDeclSynthesizer::makeDefaultArgument(const clang::ParmVarDecl *param,
                                          const swift::Type &swiftParamTy,
                                          SourceLoc paramLoc) {
  assert(param->hasDefaultArg() && "must have a C++ default argument");

  ASTContext &ctx = ImporterImpl.SwiftContext;
  auto clangFunc =
      cast<clang::FunctionDecl>(param->getParentFunctionOrMethod());

  // The generator's name is derived from the Clang declaration, so a Clang
  // parameter that gets imported twice -- as happens for an unsafe C++ method
  // imported under both its original name and its '__<name>Unsafe' spelling --
  // must share one generator, or the two would collide at link time.
  FuncDecl *funcDecl = ImporterImpl.defaultArgGenerators.lookup(param);
  if (!funcDecl) {
    std::string s;
    llvm::raw_string_ostream os(s);
    os << "__defaultArg_" << param->getFunctionScopeIndex() << "_";
    ClangImporter::Implementation::getItaniumMangledName(clangFunc, os);

    // Synthesize `func __defaultArg_XYZ() -> ParamTy { ... }`.
    DeclName funcName(ctx, DeclBaseName(ctx.getIdentifier(s)),
                      ParameterList::createEmpty(ctx));
    funcDecl = FuncDecl::createImplicit(
        ctx, StaticSpellingKind::None, funcName, paramLoc, false, false, Type(),
        {}, ParameterList::createEmpty(ctx), swiftParamTy,
        ImporterImpl.ImportedHeaderUnit);
    funcDecl->setBodySynthesizer(synthesizeDefaultArgumentBody, (void *)param);
    funcDecl->setAccess(AccessLevel::Public);
    funcDecl->addAttribute(
        new (ctx) ExportAttr(ExportKind::Implementation, /*IsImplicit=*/true));
    // At this point, the parameter/return types of funcDecl might not be
    // imported into Swift completely, meaning that their protocol conformances
    // might not be populated yet. Prevent LifetimeDependenceInfoRequest from
    // prematurely populating the conformance table for the types involved.
    ctx.evaluator.cacheOutput(LifetimeDependenceInfoRequest{funcDecl}, {});

    ImporterImpl.defaultArgGenerators[param] = funcDecl;
  }

  auto declRefExpr = new (ctx)
      DeclRefExpr(ConcreteDeclRef(funcDecl), DeclNameLoc(), /*Implicit*/ true);
  declRefExpr->setType(funcDecl->getInterfaceType());
  declRefExpr->setFunctionRefInfo(FunctionRefInfo::singleBaseNameApply());

  auto callExpr = CallExpr::createImplicit(
      ctx, declRefExpr, ArgumentList::forImplicitUnlabeled(ctx, {}));
  callExpr->setType(funcDecl->getResultInterfaceType());
  callExpr->setThrows(nullptr);

  return callExpr;
}

// MARK: C++ functional type constructors

/// Synthesizer callback for the constructor that takes a Swift closure.
///
/// \code
/// struct function<(Args...) -> ReturnType> { // imported from C++
///   init(_ closure: (Args...) -> ReturnType) { // synthesized here
///     self.init(__SwiftFunctionWrapper<...>(closure: closure)))
///   }
/// }
/// \endcode
static std::pair<BraceStmt *, bool>
synthesizeFunctionConstructorBody(AbstractFunctionDecl *afd, void *context) {
  auto constructor = cast<ConstructorDecl>(afd);
  auto functionTypeDecl = cast<StructDecl>(constructor->getParent());
  auto functionTypeClangDecl =
      cast<clang::CXXRecordDecl>(functionTypeDecl->getClangDecl());
  auto callAsFunctionDecl = static_cast<FuncDecl *>(context);

  ASTContext &ctx = constructor->getASTContext();
  clang::ASTContext &clangCtx = functionTypeClangDecl->getASTContext();
  auto clangImporter = ctx.getClangModuleLoader();
  auto &clangSema = clangImporter->getClangSema();

  // operator() might be declared on a base type of the functional type.
  auto callAsFunctionBase =
      clangImporter->getOriginalForClonedMember(callAsFunctionDecl);
  auto operatorCallDecl =
      callAsFunctionBase
          ? cast<clang::CXXMethodDecl>(callAsFunctionBase->getClangDecl())
          : cast<clang::CXXMethodDecl>(callAsFunctionDecl->getClangDecl());

  auto desugarIfTemplateSubst = [](clang::QualType type) {
    if (auto sugared = dyn_cast<clang::SubstTemplateTypeParmType>(type))
      return sugared->desugar();
    return type;
  };

  SmallVector<clang::TemplateArgument, 2> operatorCallParamTypes;
  llvm::transform(operatorCallDecl->parameters(),
                  std::back_inserter(operatorCallParamTypes),
                  [&](const clang::ParmVarDecl *paramDecl) {
                    return desugarIfTemplateSubst(paramDecl->getType());
                  });

  auto closureParamRefExr = createParamRefExpr(constructor, 0);

  auto cxxStdlibShimModule =
      ctx.getLoadedModule(ctx.getIdentifier(CXX_STDLIB_SHIM_NAME));
  SmallVector<ValueDecl *, 1> cxxStdlibShimLookupResults;
  ctx.lookupInModule(cxxStdlibShimModule, "__SwiftFunctionWrapper",
                     cxxStdlibShimLookupResults);
  ASSERT(cxxStdlibShimLookupResults.size() == 1 &&
         "Must be one exactly __SwiftFunctionWrapper");
  auto functionWrapperTemplate = cast<clang::ClassTemplateDecl>(
      cxxStdlibShimLookupResults.front()->getClangDecl());

  auto functionReturnType =
      desugarIfTemplateSubst(operatorCallDecl->getReturnType());
  auto functionType = operatorCallDecl->getType()->getAs<clang::FunctionType>();

  auto closureType = callAsFunctionDecl->getInterfaceType()
                         ->getAs<FunctionType>()
                         ->getResult()
                         ->getAs<FunctionType>();
  // Make sure we honor the C++ function type that corresponds to the closure
  // type when computing the pointer authentication discriminator. This is
  // important in cases where Swift needs to reabstract the closure, e.g. if one
  // of the parameters has a type which is conventionally passed directly in
  // C++, but indirectly in Swift, which would require a Swift thunk. In that
  // case, we need the discriminator for the thunk here, not for the original
  // closure type.
  auto ptrAuthDiscriminator =
      closureType->getPointerAuthDiscriminator(*ctx.MainModule, functionType);

  std::array<clang::TemplateArgument, 3> functionWrapperTemplateArgs = {
      clang::TemplateArgument(
          clangCtx,
          llvm::APSInt(APInt(clangCtx.getIntWidth(clangCtx.UnsignedIntTy),
                             ptrAuthDiscriminator)),
          clangCtx.UnsignedIntTy),
      clang::TemplateArgument(functionReturnType),
      clang::TemplateArgument::CreatePackCopy(clangCtx,
                                              operatorCallParamTypes)};

  // Instantiate __SwiftFunctionWrapper<...> for the closure.
  auto wrapperInstDecl = clangImporter->instantiateCXXClassTemplate(
      const_cast<clang::ClassTemplateDecl *>(functionWrapperTemplate),
      functionWrapperTemplateArgs);
  ASSERT(wrapperInstDecl && "expected __SwiftFunctionWrapper instantiation");

  auto wrapperClangDecl =
      cast<clang::CXXRecordDecl>(wrapperInstDecl->getClangDecl());
  auto wrapperClangType =
      clangCtx.getCanonicalTagType(wrapperClangDecl).withConst();

  // A stand-in for a value of the __SwiftFunctionWrapper<...> type.
  auto *fakeWrapperExpr = new (clangCtx) clang::OpaqueValueExpr(
      functionTypeClangDecl->getLocation(), wrapperClangType, clang::VK_LValue);

  auto functionTypeClangType =
      clangCtx.getCanonicalTagType(functionTypeClangDecl);
  auto functionTypeClangInfo =
      clangCtx.getTrivialTypeSourceInfo(functionTypeClangType);
  SmallVector<clang::Expr *, 1> constructExprArgs = {fakeWrapperExpr};

  // Instantiate the templated constructor that would accept the fake
  // __SwiftFunctionWrapper<...> value. The expression is discarded, so don't
  // instantiate any function bodies.
  clang::EnterExpressionEvaluationContext unevaluated(
      clangSema, clang::Sema::ExpressionEvaluationContext::Unevaluated);
  auto constructExprResult = clangSema.BuildCXXTypeConstructExpr(
      functionTypeClangInfo, functionTypeClangDecl->getLocation(),
      constructExprArgs, functionTypeClangDecl->getLocation(),
      /*ListInitialization*/ false);
  ASSERT(constructExprResult.isUsable() && "constructor expression expected");

  // Unwrap the instantiated C++ constructor.
  auto castExpr = cast<clang::CastExpr>(constructExprResult.get());
  auto bindTempExpr = cast<clang::CXXBindTemporaryExpr>(castExpr->getSubExpr());
  auto constructExpr =
      cast<clang::CXXConstructExpr>(bindTempExpr->getSubExpr());
  auto constructorDecl = constructExpr->getConstructor();

  // Import the constructor: std.function<...>(_: __SwiftFunctionWrapper<...>).
  // It will be called from the synthesized Swift AST below.
  auto functionTypeCtor =
      cast<ConstructorDecl>(clangImporter->importDeclDirectly(constructorDecl));
  functionTypeDecl->addMember(functionTypeCtor);

  // Find the constructor:
  // __SwiftFunctionWrapper<...>(closure: (Args...) -> ReturnType).
  auto wrapperInstCtorIt =
      llvm::find_if(wrapperInstDecl->getMembers(), [&](Decl *member) -> bool {
        if (auto wrapperCtor = dyn_cast<ConstructorDecl>(member)) {
          return wrapperCtor->isMemberwiseInitializer() ==
                 MemberwiseInitKind::Regular;
        }
        return false;
      });
  ASSERT(wrapperInstCtorIt != wrapperInstDecl->getMembers().end() &&
         "expected a constructor of __SwiftFunctionWrapper");
  auto wrapperInstCtor = cast<ConstructorDecl>(*wrapperInstCtorIt);

  auto wrapperInstCtorRefExpr =
      new (ctx) DeclRefExpr(wrapperInstCtor, DeclNameLoc(), /*Implicit*/ true);
  wrapperInstCtorRefExpr->setType(wrapperInstCtor->getInterfaceType());
  wrapperInstCtorRefExpr->setFunctionRefInfo(
      FunctionRefInfo::singleBaseNameApply());

  auto wrapperInstTypeExpr = TypeExpr::createImplicitForDecl(
      DeclNameLoc(), wrapperInstDecl, constructor,
      constructor->mapTypeIntoEnvironment(wrapperInstDecl->getInterfaceType()));
  auto wrapperInstInitExpr = ConstructorRefCallExpr::create(
      ctx, wrapperInstCtorRefExpr, wrapperInstTypeExpr,
      wrapperInstCtor->getMethodInterfaceType());
  wrapperInstInitExpr->setThrows(nullptr);

  // Call the constructor:
  // __SwiftFunctionWrapper<...>(closure: closure)
  auto wrapperInstInitCallExpr = CallExpr::createImplicit(
      ctx, wrapperInstInitExpr,
      ArgumentList::createImplicit(
          ctx, {Argument(SourceLoc(), ctx.getIdentifier("closure"),
                         closureParamRefExr)}));
  wrapperInstInitCallExpr->setType(wrapperInstCtor->getResultInterfaceType());
  wrapperInstInitCallExpr->setThrows(nullptr);

  auto functionTypeCtorRefExpr =
      new (ctx) DeclRefExpr(functionTypeCtor, DeclNameLoc(), /*Implicit*/ true);
  functionTypeCtorRefExpr->setType(functionTypeCtor->getInterfaceType());
  functionTypeCtorRefExpr->setFunctionRefInfo(
      FunctionRefInfo::singleBaseNameApply());

  auto underlyingFunctionCtorRefExpr = new (ctx) OtherConstructorDeclRefExpr(
      ConcreteDeclRef(functionTypeCtor), DeclNameLoc(), /*Implicit*/ true,
      functionTypeCtor->getInitializerInterfaceType());

  auto inoutSelfDecl = constructor->getImplicitSelfDecl();
  auto inoutSelfRef = new (ctx) DeclRefExpr(inoutSelfDecl, DeclNameLoc(),
                                            /*implicit*/ true);
  inoutSelfRef->setType(LValueType::get(inoutSelfDecl->getInterfaceType()));

  auto underlyingFunctionCtorCallExpr =
      DotSyntaxCallExpr::create(ctx, underlyingFunctionCtorRefExpr, SourceLoc(),
                                Argument::implicitInOut(ctx, inoutSelfRef));
  underlyingFunctionCtorCallExpr->setType(
      functionTypeCtor->getMethodInterfaceType());
  underlyingFunctionCtorCallExpr->setThrows(nullptr);

  // Finally, call the std.function constructor.
  auto functionTypeInitCallExpr = CallExpr::createImplicit(
      ctx, underlyingFunctionCtorCallExpr,
      ArgumentList::createImplicit(
          ctx, {Argument(SourceLoc(), Identifier(), wrapperInstInitCallExpr)}));
  functionTypeInitCallExpr->setType(functionTypeCtor->getResultInterfaceType());
  functionTypeInitCallExpr->setThrows(nullptr);

  auto rebindSelfExpr = new (ctx)
      RebindSelfInConstructorExpr(functionTypeInitCallExpr, inoutSelfDecl);
  rebindSelfExpr->setImplicit();

  auto returnStmt = ReturnStmt::createImplicit(ctx, /*expr*/ nullptr);

  // Create the function body.
  auto body = BraceStmt::create(ctx, SourceLoc(), {rebindSelfExpr, returnStmt},
                                SourceLoc());
  return {body, /*isTypeChecked=*/true};
}

ConstructorDecl *SwiftDeclSynthesizer::makeClosureConstructor(NominalTypeDecl *decl) {
  PrettyStackTraceDecl trace("creating a closure constructor", decl);
  assert(decl);
  ASTContext &ctx = decl->getASTContext();
  
  auto callAsFunctionOverloads = decl->lookupDirect(ctx.Id_callAsFunction);
  if (callAsFunctionOverloads.size() != 1)
    return nullptr;
  auto callAsFunctionDecl = cast<FuncDecl>(callAsFunctionOverloads.front());

  auto closureType = callAsFunctionDecl->getInterfaceType()
                       ->getAs<FunctionType>()
                         ->getResult();

  auto closureParam = new (ctx) ParamDecl(
      /*specifierLoc*/ SourceLoc(), /*argumentNameLoc*/ SourceLoc(),
      /*argumentName*/ Identifier(), /*parameterNameLoc*/ SourceLoc(),
      /*parameterName*/ ctx.getIdentifier("closure"), /*declContext*/ decl);
  closureParam->setInterfaceType(closureType);
  closureParam->setSpecifier(ParamSpecifier::Default);
  auto paramList = ParameterList::create(ctx, {closureParam});

  DeclName constructorDeclName(ctx, DeclBaseName::createConstructor(),
                               paramList);
  auto constructorDecl = new (ctx) ConstructorDecl(
      constructorDeclName, SourceLoc(),
      /*Failable*/ false, /*FailabilityLoc*/ SourceLoc(),
      /*Async*/ false, /*AsyncLoc*/ SourceLoc(),
      /*Throws*/ false, /*ThrowsLoc*/ SourceLoc(),
      /*ThrownType*/ TypeLoc(), paramList, /*GenericParams*/ nullptr, decl);
  constructorDecl->setAccess(AccessLevel::Public);
  constructorDecl->setSynthesized();
  constructorDecl->setBodySynthesizer(synthesizeFunctionConstructorBody,
                                      callAsFunctionDecl);
  return constructorDecl;
}

// MARK: C++ foreign reference type constructors

llvm::SmallVector<clang::CXXMethodDecl *, 4>
SwiftDeclSynthesizer::synthesizeStaticFactoryForCXXForeignRef(
    const clang::CXXRecordDecl *cxxRecordDecl) {

  if (!cxxRecordDecl->isCompleteDefinition() || cxxRecordDecl->isAbstract())
    return {};

  clang::ASTContext &clangCtx = cxxRecordDecl->getASTContext();
  clang::Sema &clangSema = ImporterImpl.getClangSema();

  if (clang::Sema::SFINAETrap trap(clangSema);
      !clangSema.hasReachableDefinition(
          const_cast<clang::CXXRecordDecl *>(cxxRecordDecl)))
    return {};

  clang::QualType cxxRecordTy = clangCtx.getCanonicalTagType(cxxRecordDecl);
  clang::SourceLocation cxxRecordDeclLoc = cxxRecordDecl->getLocation();

  llvm::SmallVector<clang::CXXConstructorDecl *, 4> ctorDeclsForSynth;
  for (clang::CXXConstructorDecl *ctorDecl : cxxRecordDecl->ctors()) {
    if (ctorDecl->isDeleted() || ctorDecl->getAccess() == clang::AS_private ||
        ctorDecl->getAccess() == clang::AS_protected ||
        ctorDecl->isCopyOrMoveConstructor() || ctorDecl->isVariadic())
      continue;
    ctorDeclsForSynth.push_back(ctorDecl);
  }

  if (ctorDeclsForSynth.empty())
    return {};

  clang::ImplicitAllocationParameters IAP(clang::AlignedAllocationMode::No);
  clang::Sema::SFINAETrap trap(clangSema);
  auto foundAllocation = clangSema.FindAllocationFunctions(
      cxxRecordDeclLoc, clang::SourceRange(),
      clang::AllocationFunctionScope::Both,
      clang::AllocationFunctionScope::Both, cxxRecordTy, /*IsArray=*/false, IAP,
      clang::MultiExprArg(), /*Diagnose=*/false);
  if (trap.hasErrorOccurred() || !foundAllocation)
    return {};

  clang::FunctionDecl *operatorNew = foundAllocation->OperatorNew;
  if (!operatorNew || operatorNew->isDeleted() ||
      operatorNew->getAccess() == clang::AS_private ||
      operatorNew->getAccess() == clang::AS_protected)
    return {};

  clang::QualType cxxRecordPtrTy = clangCtx.getPointerType(cxxRecordTy);
  // Adding `_Nonnull` to the return type of synthesized static factory
  bool nullabilityCannotBeAdded =
      clangSema.CheckImplicitNullabilityTypeSpecifier(
          cxxRecordPtrTy, clang::NullabilityKind::NonNull, cxxRecordDeclLoc,
          /*isParam=*/false, /*OverrideExisting=*/true);
  assert(!nullabilityCannotBeAdded &&
         "Failed to add _Nonnull specifier to synthesized "
         "static factory's return type");

  clang::IdentifierTable &clangIdents = clangCtx.Idents;

  llvm::SmallVector<clang::CXXMethodDecl *, 4> synthesizedFactories;
  unsigned int selectedCtorDeclCounter = 0;
  for (clang::CXXConstructorDecl *selectedCtorDecl : ctorDeclsForSynth) {
    unsigned int ctorParamCount = selectedCtorDecl->getNumParams();
    selectedCtorDeclCounter++;

    std::string funcName = "__returns_" + cxxRecordDecl->getNameAsString();
    if (ctorParamCount > 0)
      funcName += "_" + std::to_string(ctorParamCount) + "_params";
    funcName += "_" + std::to_string(selectedCtorDeclCounter);
    clang::IdentifierInfo *funcNameToSynth = &clangIdents.get(funcName);

    auto ctorFunctionProtoTy =
        selectedCtorDecl->getType()->getAs<clang::FunctionProtoType>();
    clang::ArrayRef<clang::QualType> paramTypes =
        ctorFunctionProtoTy->getParamTypes();
    clang::FunctionProtoType::ExtProtoInfo EPI;
    clang::QualType funcTypeToSynth =
        clangCtx.getFunctionType(cxxRecordPtrTy, paramTypes, EPI);

    auto methodBeginLoc = selectedCtorDecl->getBeginLoc(),
         methodEndLoc = selectedCtorDecl->getEndLoc(),
         methodNameLoc = selectedCtorDecl->getNameInfo().getLoc();

    if (methodBeginLoc.isInvalid() || methodEndLoc.isInvalid() ||
        methodNameLoc.isInvalid())
      methodBeginLoc = methodEndLoc = methodNameLoc = cxxRecordDeclLoc;

    clang::CXXMethodDecl *synthCxxMethodDecl = clang::CXXMethodDecl::Create(
        clangCtx, const_cast<clang::CXXRecordDecl *>(cxxRecordDecl),
        methodBeginLoc,
        clang::DeclarationNameInfo(funcNameToSynth, methodNameLoc),
        funcTypeToSynth, clangCtx.getTrivialTypeSourceInfo(funcTypeToSynth),
        clang::SC_Static, /*UsesFPIntrin=*/false, /*isInline=*/true,
        clang::ConstexprSpecKind::Unspecified, methodEndLoc);
    assert(
        synthCxxMethodDecl &&
        "Unable to synthesize static factory for c++ foreign reference type");
    synthCxxMethodDecl->setAccess(clang::AccessSpecifier::AS_public);

    llvm::SmallVector<clang::ParmVarDecl *, 4> synthParams;
    for (unsigned int i = 0; i < ctorParamCount; ++i) {
      auto *origParam = selectedCtorDecl->getParamDecl(i);
      clang::IdentifierInfo *paramIdent = origParam->getIdentifier();
      if (!paramIdent) {
        std::string dummyName = "__unnamed_param_" + std::to_string(i);
        paramIdent = &clangIdents.get(dummyName);
      }
      auto paramBeginLoc = origParam->getBeginLoc(),
           paramEndLoc = origParam->getEndLoc();
      if (paramBeginLoc.isInvalid() || paramEndLoc.isInvalid())
        paramBeginLoc = paramEndLoc = cxxRecordDeclLoc;

      clang::Expr *defaultArg = nullptr;
      if (origParam->hasDefaultArg() &&
          ImporterImpl.isDefaultArgSafeToImport(origParam))
        defaultArg = origParam->getDefaultArg();

      auto *param = clang::ParmVarDecl::Create(
          clangCtx, synthCxxMethodDecl, paramBeginLoc, paramEndLoc, paramIdent,
          origParam->getType(),
          clangCtx.getTrivialTypeSourceInfo(origParam->getType()),
          clang::SC_None, defaultArg);
      param->setScopeInfo(/*scopeDepth=*/0, /*parameterIndex=*/i);
      if (hasUnsafeAPIAttr(origParam))
        param->addAttr(clang::SwiftAttrAttr::Create(clangCtx, "import_unsafe"));
      param->setIsUsed();
      synthParams.push_back(param);
    }
    synthCxxMethodDecl->setParams(synthParams);

    if (selectedCtorDecl->hasAttrs()) {
      auto attrInfo = ReturnOwnershipInfo(selectedCtorDecl);
      if (attrInfo.hasReturnsRetained)
        synthCxxMethodDecl->addAttr(
            clang::SwiftAttrAttr::Create(clangCtx, "returns_retained"));

      if (attrInfo.hasReturnsUnretained)
        synthCxxMethodDecl->addAttr(
            clang::SwiftAttrAttr::Create(clangCtx, "returns_unretained"));

      for (auto *attr : selectedCtorDecl->getAttrs()) {
        if (isa<clang::AvailabilityAttr>(attr) ||
            isa<clang::DeprecatedAttr>(attr) ||
            isa<clang::UnavailableAttr>(attr))
          synthCxxMethodDecl->addAttr(attr->clone(clangCtx));
      }
    }

    std::string swiftInitStr = "init(";
    for (unsigned i = 0; i < ctorParamCount; ++i) {
      auto paramType = selectedCtorDecl->getParamDecl(i)->getType();
      swiftInitStr += paramType->isRValueReferenceType() ? "consuming:" : "_:";
    }
    swiftInitStr += ")";
    synthCxxMethodDecl->addAttr(
        clang::SwiftNameAttr::Create(clangCtx, swiftInitStr));

    auto ctorArgs = buildClangForwardingArgs(clangCtx, clangSema, synthParams,
                                             ImporterImpl);
    llvm::SmallVector<clang::Expr *, 4> ctorArgsToAdd;

    if (clangSema.CompleteConstructorCall(
            selectedCtorDecl, cxxRecordTy, ctorArgs,
            selectedCtorDecl->getLocation(), ctorArgsToAdd))
      continue;

    clang::ExprResult synthCtorExprResult = clangSema.BuildCXXConstructExpr(
        clang::SourceLocation(), cxxRecordTy, selectedCtorDecl,
        /*Elidable=*/false, ctorArgsToAdd,
        /*HadMultipleCandidates=*/false,
        /*IsListInitialization=*/false,
        /*IsStdInitListInitialization=*/false,
        /*RequiresZeroInit=*/false, clang::CXXConstructionKind::Complete,
        clang::SourceRange());
    if (synthCtorExprResult.isInvalid())
      continue;
    clang::Expr *synthCtorExpr = synthCtorExprResult.get();

    clang::ExprResult synthNewExprResult = clangSema.BuildCXXNew(
        clang::SourceRange(), /*UseGlobal=*/false, clang::SourceLocation(), {},
        clang::SourceLocation(), clang::SourceRange(), cxxRecordTy,
        clangCtx.getTrivialTypeSourceInfo(cxxRecordTy), std::nullopt,
        cxxRecordDeclLoc, synthCtorExpr);
    // NOTE: ^ some valid location is needed here because BuildCXXNew uses that
    //       to determine the CXXNewInitializationStyle
    if (synthNewExprResult.isInvalid())
      continue;
    auto *synthNewExpr = cast<clang::CXXNewExpr>(synthNewExprResult.get());

    clang::ReturnStmt *synthRetStmt =
        createClangReturnStmt(clangCtx, synthNewExpr);
    assert(synthRetStmt && "Unable to synthesize return statement for "
                           "static factory of c++ foreign reference type");

    clang::CompoundStmt *synthFuncBody = clang::CompoundStmt::Create(
        clangCtx, {synthRetStmt}, clang::FPOptionsOverride(),
        clang::SourceLocation(), clang::SourceLocation());
    assert(synthRetStmt && "Unable to synthesize function body for static "
                           "factory of c++ foreign reference type");

    synthCxxMethodDecl->setBody(synthFuncBody);
    synthCxxMethodDecl->addAttr(clang::NoDebugAttr::CreateImplicit(clangCtx));

    synthCxxMethodDecl->setImplicit();
    synthCxxMethodDecl->setImplicitlyInline();

    ImporterImpl.foreignReferenceFactoryToOriginalConstructor[synthCxxMethodDecl] =
        selectedCtorDecl;
    synthesizedFactories.push_back(synthCxxMethodDecl);
  }

  return synthesizedFactories;
}

FuncDecl *SwiftDeclSynthesizer::makeBaseClassPointerCastFunction(
    const clang::CXXRecordDecl *derivedClass,
    const clang::CXXRecordDecl *baseClass) {
  auto key = std::make_pair(derivedClass->getCanonicalDecl(),
                            baseClass->getCanonicalDecl());
  auto &cache = ImporterImpl.synthesizedBaseCastFunctions;

  if (auto [it, inserted] = cache.try_emplace(key, nullptr); !inserted)
    return it->second;

  auto &clangCtx = ImporterImpl.getClangASTContext();
  auto &clangSema = ImporterImpl.getClangSema();

  clang::SourceLocation loc = derivedClass->getLocation();
  clang::DeclContext *TUDC = clangCtx.getTranslationUnitDecl();

  clang::Sema::SFINAETrap trap(clangSema);

  // Build `Derived * _Nonnull` and `Base * _Nonnull`, and the function type.
  clang::QualType derivedTy = clangCtx.getCanonicalTagType(derivedClass),
                  baseTy = clangCtx.getCanonicalTagType(baseClass);

  clang::QualType derivedPtrTy = clangCtx.getPointerType(derivedTy),
                  basePtrTy = clangCtx.getPointerType(baseTy);

  if (clangSema.CheckImplicitNullabilityTypeSpecifier(
          derivedPtrTy, clang::NullabilityKind::NonNull, loc, /*isParam=*/true,
          /*OverrideExisting=*/true))
    return nullptr;
  if (clangSema.CheckImplicitNullabilityTypeSpecifier(
          basePtrTy, clang::NullabilityKind::NonNull, loc, /*isParam=*/false,
          /*OverrideExisting=*/true))
    return nullptr;

  // The cast can't throw, so say so in its type. Otherwise every call to it
  // from Swift needs an exception landing pad.
  clang::FunctionProtoType::ExtProtoInfo prototypeInfo;
  prototypeInfo.ExceptionSpec.Type = clang::EST_BasicNoexcept;
  clang::QualType funcTy =
      clangCtx.getFunctionType(basePtrTy, {derivedPtrTy}, prototypeInfo);

  // Build a deterministic, unique name from the mangled canonical types of the
  // derived and base classes, to avoid collisions in the SwiftLookupTable.
  clang::DeclarationName declName;
  {
    std::string funcName;
    llvm::raw_string_ostream os(funcName);
    std::unique_ptr<clang::ItaniumMangleContext> mangler{
        clang::ItaniumMangleContext::create(clangCtx,
                                            clangCtx.getDiagnostics())};
    os << "__swift_interopStaticCast_";
    mangler->mangleCanonicalTypeName(derivedTy, os);
    os << "_to_";
    mangler->mangleCanonicalTypeName(baseTy, os);

    declName = clang::DeclarationName(&clangCtx.Idents.get(os.str()));
  }

  auto *castDecl = createClangFunctionDecl(clangCtx, TUDC, declName, funcTy);

  auto *paramDecl =
      createClangParmVarDecl(clangCtx, castDecl, nullptr, derivedPtrTy);
  auto *paramRefExpr = createClangDeclRefExpr(clangCtx, paramDecl, derivedPtrTy,
                                              clang::VK_LValue);
  castDecl->setParams({paramDecl});

  // Synthesize the derived-to-base conversion `return from;` bypassing base
  // access. The conversion accounts for base subobjects at a non-zero offset
  // within the derived object.
  auto from = clangSema.DefaultLvalueConversion(paramRefExpr);
  if (!from.isUsable())
    return nullptr;
  clang::CastKind castKind;
  clang::CXXCastPath castPath;
  if (clangSema.CheckPointerConversion(from.get(), basePtrTy, castKind,
                                       castPath, /*IgnoreBaseAccess=*/true))
    return nullptr;
  auto castResult = clangSema.ImpCastExprToType(from.get(), basePtrTy, castKind,
                                                clang::VK_PRValue, &castPath);
  if (!castResult.isUsable() || trap.hasErrorOccurred())
    return nullptr;

  castDecl->setBody(createClangReturnStmt(clangCtx, castResult.get()));

  ImporterImpl.registerSynthesizedClangDecl(castDecl, derivedClass);

  auto *importedFn = dyn_cast_or_null<FuncDecl>(
      ImporterImpl.importDecl(castDecl, ImporterImpl.CurrentVersion));

  // N.B. we need to do another lookup here because the import above may have
  // invalidated the iterator from the beginning of this function.
  cache[key] = importedFn;
  return importedFn;
}

static std::pair<BraceStmt *, bool>
synthesizeAvailabilityDomainPredicateBody(AbstractFunctionDecl *afd,
                                          void *context) {
  auto clangVarDecl = static_cast<const clang::VarDecl *>(context);
  clang::ASTContext &clangCtx = clangVarDecl->getASTContext();
  auto domainInfo =
      clangCtx.getFeatureAvailInfo(const_cast<clang::VarDecl *>(clangVarDecl));
  ASSERT(domainInfo.second.Call);

  auto funcDecl = cast<FuncDecl>(afd);
  ASTContext &ctx = funcDecl->getASTContext();

  // Extract the user's predicate function from the call expression that Clang
  // built for us.
  auto *clangCallExpr =
      cast<clang::CallExpr>(domainInfo.second.Call->IgnoreImplicit());
  auto *clangPredicateDecl = clangCallExpr->getDirectCallee();
  if (!clangPredicateDecl)
    return {nullptr, /*isTypeChecked=*/true};

  // Import `func {predicate}() -> CInt` into Swift.
  auto predicateFuncDecl = dyn_cast_or_null<FuncDecl>(
      ctx.getClangModuleLoader()->importDeclDirectly(clangPredicateDecl));
  if (!predicateFuncDecl)
    return {nullptr, /*isTypeChecked=*/true};

  auto *predicateFuncRef = new (ctx) DeclRefExpr(
      ConcreteDeclRef(predicateFuncDecl), DeclNameLoc(), /*Implicit=*/true);
  predicateFuncRef->setType(predicateFuncDecl->getInterfaceType());

  // Synthesize `{predicate}()`.
  auto *predicateCall = CallExpr::createImplicit(
      ctx, predicateFuncRef, ArgumentList::createImplicit(ctx, {}));
  predicateCall->setType(predicateFuncDecl->getResultInterfaceType());
  predicateCall->setThrows(nullptr);

  // The Clang predicate returns `int`; convert the result to `Builtin.Int1`
  // by writing `({predicate}() != 0)._value`. The type checker resolves the
  // operator and member references.
  auto *zeroLiteral =
      IntegerLiteralExpr::createFromUnsigned(ctx, 0, SourceLoc());
  auto *neqOp = new (ctx)
      UnresolvedDeclRefExpr(DeclNameRef(ctx.getIdentifier("!=")),
                            DeclRefKind::BinaryOperator, DeclNameLoc());
  auto *neqExpr = BinaryExpr::create(ctx, predicateCall, neqOp, zeroLiteral,
                                     /*implicit=*/true);

  auto *memberRef =
      UnresolvedDotExpr::createImplicit(ctx, neqExpr, ctx.Id_value_);

  auto *returnStmt = ReturnStmt::createImplicit(ctx, memberRef);
  auto body = BraceStmt::create(ctx, SourceLoc(), {returnStmt}, SourceLoc(),
                                /*implicit=*/true);

  return {body, /*isTypeChecked=*/false};
}

/// Mark the given declaration as always deprecated for the given reason.
static void markDeprecated(Decl *decl, llvm::Twine message) {
  ASTContext &ctx = decl->getASTContext();
  decl->addAttribute(AvailableAttr::createUniversallyDeprecated(
      ctx, ctx.AllocateCopy(message.str())));
}

static bool copyConstructorIsDefaulted(const clang::CXXRecordDecl *decl) {
  auto ctor = llvm::find_if(decl->ctors(), [](clang::CXXConstructorDecl *ctor) {
    return ctor->isCopyConstructor();
  });

  assert(ctor != decl->ctor_end());
  return ctor->isDefaulted();
}

static bool copyAssignOperatorIsDefaulted(const clang::CXXRecordDecl *decl) {
  auto copyAssignOp = llvm::find_if(decl->decls(), [](clang::Decl *member) {
    if (auto method = dyn_cast<clang::CXXMethodDecl>(member))
      return method->isCopyAssignmentOperator();
    return false;
  });

  assert(copyAssignOp != decl->decls_end());
  return cast<clang::CXXMethodDecl>(*copyAssignOp)->isDefaulted();
}

/// Recursively checks that there are no user-provided copy constructors or
/// destructors in any fields or base classes.
/// Does not check C++ records with specific API annotations.
static bool isSufficientlyTrivial(const clang::CXXRecordDecl *decl) {
  // Probably a class template that has not yet been specialized:
  if (!decl->getDefinition())
    return true;

  if ((decl->hasUserDeclaredCopyConstructor() &&
       !copyConstructorIsDefaulted(decl)) ||
      (decl->hasUserDeclaredCopyAssignment() &&
       !copyAssignOperatorIsDefaulted(decl)) ||
      (decl->hasUserDeclaredDestructor() && decl->getDestructor() &&
       !decl->getDestructor()->isDefaulted()))
    return false;

  // Whether a base or field of this type makes the record non-trivial.
  auto isNonTrivial = [](clang::QualType t) {
    // N.B. Use Type::getAsCXXRecordDecl() rather than reaching for
    // RecordType::getDecl(): the latter can be any declaration of the record,
    // and Swift attributes are not propagated across redeclarations.
    if (auto *cxxRecord = t->getAsCXXRecordDecl()) {
      if (hasImportReferenceAttr(cxxRecord) || hasOwnedValueAttr(cxxRecord) ||
          hasUnsafeAPIAttr(cxxRecord))
        return false;

      return !isSufficientlyTrivial(cxxRecord);
    }

    return false;
  };

  return !anySubobjectTypeSatisfies(decl, isNonTrivial);
}

/// Find an explicitly-provided "destroy" operation specified for the
/// given Clang type and return it.
FuncDecl *SwiftDeclSynthesizer::findExplicitDestroy(
    NominalTypeDecl *nominal, const clang::RecordDecl *clangType) {
  llvm::SmallPtrSet<FuncDecl *, 2> matchingDestroyFuncs;
  llvm::TinyPtrVector<FuncDecl *> nonMatchingDestroyFuncs;
  for (auto *swiftAttr : clangType->specific_attrs<clang::SwiftAttrAttr>()) {
    auto destroyFuncName = swiftAttr->getAttribute();
    if (!destroyFuncName.consume_front("destroy:"))
      continue;

    auto decls = getValueDeclsForName(nominal, destroyFuncName);
    for (auto decl : decls) {
      auto func = dyn_cast<FuncDecl>(decl);
      if (!func)
        continue;

      auto params = func->getParameters();
      if (params->size() != 1) {
        nonMatchingDestroyFuncs.push_back(func);
        continue;
      }

      if (!params->get(0)->getInterfaceType()->isEqual(
              nominal->getDeclaredInterfaceType())) {
        nonMatchingDestroyFuncs.push_back(func);
        continue;
      }

      matchingDestroyFuncs.insert(func);
    }
  }

  switch (matchingDestroyFuncs.size()) {
  case 0:
    if (!nonMatchingDestroyFuncs.empty()) {
      markDeprecated(
          nominal,
          "destroy function '" +
           nonMatchingDestroyFuncs.front()->getName().getBaseName()
             .userFacingName() +
           "' must have a single parameter with type '" +
           nominal->getDeclaredInterfaceType().getString() + "'");
    }

    return nullptr;

  case 1:
    // Handled below.
    break;

  default: {
    auto iter = matchingDestroyFuncs.begin();
    auto first = *iter++;
    auto second = *iter;
    markDeprecated(
        nominal,
        "multiple destroy operations ('" +
          first->getName().getBaseName().userFacingName() +
          "' and '" +
          second->getName().getBaseName().userFacingName() +
          "') provided for type");
    return nullptr;
  }
  }

  auto destroyFunc = *matchingDestroyFuncs.begin();

  // If this type isn't imported as noncopyable, we can't respect the request
  // for a destroy operation.
  ASTContext &ctx = ImporterImpl.SwiftContext;
  CxxValueSemanticsKind valueSemanticsKind;
  {
    auto *clangDeclType = ImporterImpl.getClangASTContext()
                              .getCanonicalTagType(clangType)
                              .getTypePtr();

    valueSemanticsKind = getCxxValueSemanticsKind(clangDeclType, ImporterImpl);
  }

  if (valueSemanticsKind == CxxValueSemanticsKind::Unknown)
    return nullptr;

  auto cxxRecordSemanticsKind = evaluateOrDefault(
      ctx.evaluator, CxxRecordSemantics({clangType, ctx}), {});
  switch (cxxRecordSemanticsKind) {
  case CxxRecordSemanticsKind::Value:
  case CxxRecordSemanticsKind::Reference:
    if (auto cxxRecord = dyn_cast<clang::CXXRecordDecl>(clangType)) {
      if (!isSufficientlyTrivial(cxxRecord)) {
        markDeprecated(
            nominal,
            "destroy operation '" +
              destroyFunc->getName().getBaseName().userFacingName() +
              "' is not allowed on types with a non-trivial destructor");
        return nullptr;
      }
    }

    if (valueSemanticsKind == CxxValueSemanticsKind::MoveOnly)
      return destroyFunc;

    markDeprecated(
        nominal,
        "destroy operation '" +
          destroyFunc->getName().getBaseName().userFacingName() +
          "' is only allowed on non-copyable types; "
          "did you mean to use SWIFT_NONCOPYABLE?");
    return nullptr;

  case CxxRecordSemanticsKind::Iterator:
  case CxxRecordSemanticsKind::SwiftClassType:
    return nullptr;
  }
  llvm_unreachable("covered switch");
}

/// Function body synthesizer for a deinit of a noncopyable type, which
/// passes "self" to the given "destroy" function.
static std::pair<BraceStmt *, bool>
synthesizeDeinitBodyForCustomDestroy(
    AbstractFunctionDecl *deinitFunc, void *opaqueDestroyFunc) {
  auto deinit = cast<DestructorDecl>(deinitFunc);
  auto destroyFunc = static_cast<FuncDecl *>(opaqueDestroyFunc);

  ASTContext &ctx = deinit->getASTContext();
  auto funcRef = new (ctx) DeclRefExpr(
      destroyFunc, DeclNameLoc(), /*Implicit=*/true);
  auto selfRef = new (ctx) DeclRefExpr(
      deinit->getImplicitSelfDecl(), DeclNameLoc(), /*Implicit=*/true);
  auto callExpr = CallExpr::createImplicit(
      ctx, funcRef,
      ArgumentList::createImplicit(
        ctx,
        { Argument(SourceLoc(), Identifier(), selfRef)}
      )
  );

  auto braceStmt = BraceStmt::createImplicit(ctx, { ASTNode(callExpr) });
  return std::make_pair(braceStmt, /*typechecked=*/false);
}

void SwiftDeclSynthesizer::addExplicitDeinitIfRequired(
    NominalTypeDecl *nominal, const clang::RecordDecl *clangType) {
  auto destroyFunc = findExplicitDestroy(nominal, clangType);
  if (!destroyFunc)
    return;

  ASTContext &ctx = nominal->getASTContext();
  auto destructor = new (ctx) DestructorDecl(SourceLoc(), nominal);
  destructor->setSynthesized(true);
  destructor->copyFormalAccessFrom(nominal, /*sourceIsParentContext*/true);
  destructor->setBodySynthesizer(
      synthesizeDeinitBodyForCustomDestroy, destroyFunc);

  nominal->addMember(destructor);
}

FuncDecl *SwiftDeclSynthesizer::makeAvailabilityDomainPredicate(
    const clang::VarDecl *var) {
  ASTContext &ctx = ImporterImpl.SwiftContext;
  clang::ASTContext &clangCtx = var->getASTContext();
  auto featureInfo =
      clangCtx.getFeatureAvailInfo(const_cast<clang::VarDecl *>(var));

  // If the decl doesn't represent and availability domain, skip it.
  if (featureInfo.first.empty())
    return nullptr;

  // Only dynamic availability domains require a predicate function.
  if (featureInfo.second.Kind != clang::FeatureAvailKind::Dynamic)
    return nullptr;

  if (!featureInfo.second.Call)
    return nullptr;

  // Synthesize `func __swift_XYZ_isAvailable() -> Builtin.Int1 { ... }`.
  std::string s;
  llvm::raw_string_ostream os(s);
  os << "__swift_" << featureInfo.first << "_isAvailable";
  DeclName funcName(ctx, DeclBaseName(ctx.getIdentifier(s)),
                    ParameterList::createEmpty(ctx));

  auto funcDecl = FuncDecl::createImplicit(
      ctx, StaticSpellingKind::None, funcName, SourceLoc(), /*Async=*/false,
      /*Throws=*/false, Type(), {}, ParameterList::createEmpty(ctx),
      BuiltinIntegerType::get(1, ctx), ImporterImpl.ImportedHeaderUnit);
  funcDecl->setBodySynthesizer(synthesizeAvailabilityDomainPredicateBody,
                               (void *)var);
  funcDecl->setAccess(AccessLevel::Public);
  funcDecl->addAttribute(
      new (ctx) ExportAttr(ExportKind::Implementation, /*IsImplicit=*/true));

  ImporterImpl.availabilityDomainPredicates[var] = funcDecl;

  return funcDecl;
}
