//===--- ImportDecl.cpp - Import Clang Declarations -----------------------===//
//
// This source file is part of the Swift.org open source project
//
// Copyright (c) 2014 - 2018 Apple Inc. and the Swift project authors
// Licensed under Apache License v2.0 with Runtime Library Exception
//
// See https://swift.org/LICENSE.txt for license information
// See https://swift.org/CONTRIBUTORS.txt for the list of Swift project authors
//
//===----------------------------------------------------------------------===//
///
/// This file infers and attaches macros to imported decls based on their attributes.
///
//===----------------------------------------------------------------------===//

#include "ImporterImpl.h"
#include "swift/AST/ASTContext.h"
#include "swift/AST/ASTPrinter.h"
#include "swift/AST/Attr.h"
#include "swift/AST/Decl.h"
#include "swift/AST/DiagnosticsClangImporter.h"
#include "swift/AST/DiagnosticsSema.h"
#include "swift/AST/Import.h"
#include "swift/AST/MacroDefinition.h"
#include "swift/AST/ParameterList.h"
#include "swift/AST/TypeCheckRequests.h"
#include "swift/AST/TypeWalker.h"
#include "swift/Basic/Defer.h"
#include "swift/ClangImporter/ClangImporterRequests.h"

#include "clang/AST/ASTContext.h"
#include "clang/AST/Attr.h"
#include "clang/AST/Decl.h"
#include "clang/AST/DeclCXX.h"
#include "clang/AST/DeclObjC.h"
#include "clang/AST/DeclarationName.h"
#include "clang/AST/Expr.h"
#include "clang/AST/RecursiveASTVisitor.h"
#include "clang/AST/StmtVisitor.h"
#include "clang/AST/Type.h"
#include "clang/Basic/Module.h"
#include "clang/Sema/Overload.h"
#include "llvm-c/Types.h"
#include "llvm/ADT/SmallPtrSet.h"
#include "llvm/Support/Casting.h"
#include <optional>

using namespace swift;
using namespace importer;

#define DEBUG_TYPE "safe-interop-wrappers"

#define DLOG(x) LLVM_DEBUG(LogIndentTracker::indent(DBGS) << x)

#ifndef NDEBUG
#define DBGS llvm::dbgs() << "[swiftify:" << __LINE__ << "] "
#define DUMP(x) DLOG(""); x->dump(llvm::errs())
#define DLOG_SCOPE(x) DLOG(x); LogIndentTracker Scope
#else
#define DLOG_SCOPE(x) do {} while(false);
#endif

namespace {
#ifndef NDEBUG
struct LogIndentTracker {
  static thread_local uint8_t LogIndent;
  static llvm::raw_ostream &indent(llvm::raw_ostream &out) {
    for (uint8_t i = 0; i < LogIndent; i++)
      out << "| ";
    return out;
  }

  LogIndentTracker() {
    LogIndent++;
  }
  ~LogIndentTracker() {
    LogIndent--;
  }
};
thread_local uint8_t LogIndentTracker::LogIndent = 0;
#endif

ValueDecl *getKnownSingleDecl(ASTContext &SwiftContext, StringRef DeclName) {
  SmallVector<ValueDecl *, 1> decls;
  SwiftContext.lookupInSwiftModule(DeclName, decls);
  ASSERT(decls.size() < 2);
  if (decls.size() != 1) return nullptr;
  return decls[0];
}

static bool isStdSpanType(clang::QualType clangType) {
  const auto *decl = clangType->getAsTagDecl();
  return decl && decl->isInStdNamespace() && decl->getName() == "span";
}

static clang::QualType getStdSpanElementType(clang::QualType clangType) {
  ASSERT(isStdSpanType(clangType));
  auto *decl = dyn_cast<clang::ClassTemplateSpecializationDecl>(
      clangType->getAsCXXRecordDecl());
  return decl ? decl->getTemplateArgs()[0].getAsType() : clang::QualType();
}

/// Returns the index of the Swift parameter that the clang parameter at
/// \p clangIndex was imported as, or std::nullopt if it was imported as `self`.
static std::optional<size_t>
getSwiftParamIndex(const AbstractFunctionDecl *MappedDecl, size_t clangIndex) {
  if (!MappedDecl->isImportAsInstanceMember())
    return clangIndex;
  size_t selfIndex = MappedDecl->getSelfIndex();
  if (clangIndex == selfIndex)
    return std::nullopt;
  return clangIndex < selfIndex ? clangIndex : clangIndex - 1;
}

/// Returns the Swift type that \p clangParam was imported as, which is the type
/// of `self` if it was imported as `self`.
static Type getImportedParamType(const AbstractFunctionDecl *MappedDecl,
                                 const clang::ParmVarDecl *clangParam) {
  std::optional<size_t> index =
      getSwiftParamIndex(MappedDecl, clangParam->getFunctionScopeIndex());
  if (!index)
    return MappedDecl->getImplicitSelfDecl(/*createIfNeeded*/ true)
        ->getInterfaceType();
  const auto *params = MappedDecl->getParameters();
  if (*index >= params->size())
    return Type();
  return params->get(*index)->getInterfaceType();
}

// Walks a clang `Expr` tree that appears as a `__counted_by` /
// `__sized_by` count expression and emits an equivalent Swift expression.
struct SwiftCountExprEmitter
    : clang::ConstStmtVisitor<SwiftCountExprEmitter, bool> {
  ClangImporter::Implementation &CI;
  /// The imported function whose count expression is being emitted.
  const AbstractFunctionDecl *MappedDecl;
  /// Whether the count expression is just a reference to a declaration, such as
  /// a parameter name, ignoring parentheses and casts that don't change the
  /// type (see stripValuePreservingCasts).
  bool isSimpleDeclRef = false;
  /// Whether the count expression refers to a value whose type is a
  /// `swift_newtype` typedef, which isn't supported yet.
  bool usesSwiftNewtype = false;
  llvm::SmallString<128> result;
  llvm::raw_svector_ostream out;

  SwiftCountExprEmitter(ClangImporter::Implementation &Impl,
                        const AbstractFunctionDecl *MappedDecl)
      : CI(Impl), MappedDecl(MappedDecl), out(result) {}

  /// Computes Swift representation of \p countExpr as a string.
  /// Use `str()` to get access to the computed string.
  /// \return true iff a string was successfully computed
  bool computeSwiftCountExpr(const clang::Expr *countExpr) {
    // Detect if the count expression is just a use of a DeclRefExpr.
    // This is used later in VisitDeclRefExpr.
    isSimpleDeclRef =
        isa<clang::DeclRefExpr>(stripValuePreservingCasts(countExpr));
    bool success = Visit(countExpr);
    // If we failed make the string empty to leave it in a well defined state.
    if (!success)
      result.clear();
    return success;
  }

  StringRef str() const { return result; }

  bool VisitDeclRefExpr(const clang::DeclRefExpr *e) {
    const clang::DeclarationName name = e->getDecl()->getDeclName();
    if (name.getNameKind() != clang::DeclarationName::Identifier ||
        name.isEmpty()) {
      DLOG("Unsupported decl name in count expr\n");
      return false;
    }
    Type swiftTypeForDecl = getImportedType(e->getDecl());
    // FIXME: A `swift_newtype` typedef is imported as a struct that wraps the
    // underlying value, which count expressions don't support yet.
    // (https://github.com/swiftlang/swift/issues/94222)
    if (isSwiftNewtype(swiftTypeForDecl)) {
      DLOG("Unsupported swift_newtype value in count expr\n");
      usesSwiftNewtype = true;
      return false;
    }
    // Literals and casts are emitted using the Swift name of their canonical
    // C type, but parameters and global variables are referenced by name and
    // so have the type they were imported as. When those differ (e.g. `size_t`
    // is imported as `Int`, but `size_t`'s canonical type `unsigned long` is
    // imported into Swift as `CUnsignedLong`), convert the used declaration so
    // that it can be combined with the rest of the expression without type
    // errors. Like other implicit conversions (see visitCastImpl) this uses a
    // plain `T(x)`, which traps if the value doesn't fit, e.g. a negative
    // `Int`.
    //
    // We avoid adding the explicit cast if the count expression is a simple
    // decl ref because adding the cast would break how _SwiftifyImport handles
    // this case. In this case _SwiftifyImport removes the count parameter from
    // the function entirely because the count can come directly from the Span
    // or UnsafeMutableBufferPointer. _SwiftifyImport currently relies on seeing
    // just a simple decl to make this decision.
    //
    // FIXME: This also skips the conversion for counts on return values, where
    // the parameter is never removed.
    // (https://github.com/swiftlang/swift/issues/94221)
    if (!isSimpleDeclRef)
      if (std::optional<StringRef> swiftTypeNameForCanonicalCType =
              getCanonicalTypeNameIfImportedDifferently(e, swiftTypeForDecl)) {
        out << *swiftTypeNameForCanonicalCType << '(' << e->getDecl()->getName()
            << ')';
        return true;
      }
    out << e->getDecl()->getName();
    return true;
  }

  bool VisitIntegerLiteral(const clang::IntegerLiteral *IL) {
    const auto *bt = IL->getType()->getAs<clang::BuiltinType>();
    if (!bt)
      return false;
    bool isSigned = IL->getType()->isSignedIntegerType();
    llvm::SmallString<20> valueStr;
    IL->getValue().toString(valueStr, /*Radix=*/10, isSigned);
    std::optional<StringRef> swiftName = getBuiltinTypeSwiftName(bt);
    if (!swiftName) {
      DLOG("Unsupported integer literal type\n");
      return false;
    }
    out << *swiftName << '(' << valueStr << ')';
    return true;
  }

  bool VisitImplicitCastExpr(const clang::ImplicitCastExpr *c) {
    return visitCastImpl(c);
  }

  bool VisitCStyleCastExpr(const clang::CStyleCastExpr *c) {
    return visitCastImpl(c);
  }

  bool VisitParenExpr(const clang::ParenExpr *p) {
    out << '(';
    if (!Visit(p->getSubExpr()))
      return false;
    out << ')';
    return true;
  }

  bool VisitUnaryOperator(const clang::UnaryOperator *unop) {
    char op;
    switch (unop->getOpcode()) {
#define UNOP(variant, c)                                                       \
  case clang::variant:                                                         \
    op = c;                                                                    \
    break
      UNOP(UO_Plus, '+');
      UNOP(UO_Minus, '-');
      UNOP(UO_Not, '~');
#undef UNOP
    default:
      DLOG("Unsupported unary operator\n");
      return false;
    }
    out << op;
    return Visit(unop->getSubExpr());
  }

  bool VisitBinaryOperator(const clang::BinaryOperator *binop) {
    StringRef op;
    switch (binop->getOpcode()) {
#define BINOP(variant, string)                                                 \
  case clang::variant:                                                         \
    op = " " string " ";                                                       \
    break
      BINOP(BO_Add, "+");
      BINOP(BO_Sub, "-");
      BINOP(BO_Mul, "*");
      BINOP(BO_Div, "/");
      BINOP(BO_Rem, "%");
      BINOP(BO_Shl, "<<");
      BINOP(BO_Shr, ">>");
      BINOP(BO_And, "&");
      BINOP(BO_Or, "|");
      BINOP(BO_Xor, "^");
#undef BINOP
    default:
      DLOG("Unsupported binary operator\n");
      return false;
    }
    // Always parenthesize binary operations: Swift and C disagree on the
    // relative precedence of `<<`/`>>` vs `+`/`-` and `&` vs `+`/`-`, so
    // unparenthesized output could change meaning across languages.
    out << '(';
    if (!Visit(binop->getLHS()))
      return false;
    out << op;
    if (!Visit(binop->getRHS()))
      return false;
    out << ')';
    return true;
  }

  bool VisitStmt(const clang::Stmt *) {
    DLOG("Ignoring count parameter with unsupported expression\n");
    return false;
  }

private:
  // Clients must use computeSwiftCountExpr(), which sets up state for the whole
  // count expression. Visit() is only for subexpressions.
  using clang::ConstStmtVisitor<SwiftCountExprEmitter, bool>::Visit;

  /// Strips parentheses, and casts that don't change the type apart from
  /// typedefs and qualifiers, such as an implicit lvalue-to-rvalue conversion,
  /// or `(size_t)n` when `n` is already a `size_t`.
  static const clang::Expr *stripValuePreservingCasts(const clang::Expr *e) {
    while (e) {
      if (const auto *p = dyn_cast<clang::ParenExpr>(e)) {
        e = p->getSubExpr();
        continue;
      }
      const auto *c = dyn_cast<clang::CastExpr>(e);
      if (!c || (c->getCastKind() != clang::CK_LValueToRValue &&
                 c->getCastKind() != clang::CK_NoOp))
        break;
      e = c->getSubExpr();
    }
    return e;
  }

  /// Returns the Swift type of \p decl, if it is a parameter of the function
  /// being swiftified or a global variable, or a null type otherwise.
  Type getImportedType(const clang::ValueDecl *decl) {
    if (const auto *param = dyn_cast<clang::ParmVarDecl>(decl))
      return getImportedParamType(MappedDecl, param);
    // Get the type of a global without importing it. We're in the middle of
    // importing the function, and importing the global here can import it
    // twice: for a static data member, importing it first imports its class,
    // which imports the member too.
    if (const auto *var = dyn_cast<clang::VarDecl>(decl))
      if (ClangModuleUnit *module = CI.getClangModuleForDecl(var))
        return CI.importClangVarType(var, isInSystemModule(module)).getType();
    return Type();
  }

  /// Returns true if \p type is the struct that a `swift_newtype` typedef was
  /// imported as. For example, this C typedef:
  ///
  /// \code
  /// typedef size_t MySize __attribute__((swift_newtype(struct)));
  /// \endcode
  ///
  /// is imported into Swift as:
  ///
  /// \code
  /// struct MySize : Hashable, Equatable, _SwiftNewtypeWrapper,
  ///                 RawRepresentable, @unchecked Sendable {
  ///   init(_ rawValue: Int)
  ///   init(rawValue: Int)
  ///   let rawValue: Int
  ///   typealias RawValue = Int
  /// }
  /// \endcode
  bool isSwiftNewtype(Type type) {
    if (!type)
      return false;
    const auto *structDecl =
        dyn_cast_or_null<StructDecl>(type->getAnyNominal());
    if (!structDecl)
      return false;
    const auto *typedefDecl =
        dyn_cast_or_null<clang::TypedefNameDecl>(structDecl->getClangDecl());
    return typedefDecl && getSwiftNewtypeAttr(typedefDecl, CI.CurrentVersion);
  }

  /// If \p e refers to a parameter or global variable whose imported Swift
  /// type, \p swiftTypeForDecl (see getImportedType), differs from the Swift
  /// type of its canonical C type, returns the name of the latter.
  std::optional<StringRef>
  getCanonicalTypeNameIfImportedDifferently(const clang::DeclRefExpr *e,
                                            Type swiftTypeForDecl) {
    const clang::ValueDecl *decl = e->getDecl();
    // Only support integer types for now.
    if (!swiftTypeForDecl || !swiftTypeForDecl->isStdlibInteger())
      return std::nullopt;
    // Use the type of `e`, the reference in the count expression, rather than
    // `decl->getType()`. They differ for C++ references: for a parameter
    // `const size_t &n`, `decl->getType()` is `const size_t &`, which isn't a
    // builtin type, but `n` in the count has type `const size_t`. That's also
    // the type the parameter is imported as, since the importer imports a
    // reference parameter as the type it refers to.
    std::optional<StringRef> swiftTypeNameForCanonicalCType =
        getBuiltinTypeSwiftName(e->getType());
    if (!swiftTypeNameForCanonicalCType)
      return std::nullopt;

    Type swiftTypeForCanonicalCType = CI.getNamedSwiftType(
        CI.getStdlibModule(), *swiftTypeNameForCanonicalCType);
    if (!swiftTypeForCanonicalCType ||
        !swiftTypeForCanonicalCType->isStdlibInteger() ||
        swiftTypeForDecl->isEqual(swiftTypeForCanonicalCType))
      return std::nullopt;
    DLOG("Converting reference to '"
         << decl->getName() << "' imported as '"
         << swiftTypeForDecl->getString() << "' to '"
         << *swiftTypeNameForCanonicalCType << "'\n");
    return swiftTypeNameForCanonicalCType;
  }

  bool visitCastImpl(const clang::CastExpr *c) {
    ASSERT(isa<clang::CStyleCastExpr>(c) || isa<clang::ImplicitCastExpr>(c));
    using CK = clang::CastKind;
    switch (c->getCastKind()) {
    case CK::CK_LValueToRValue:
    case CK::CK_NoOp:
    case CK::CK_ArrayToPointerDecay:
    case CK::CK_FunctionToPointerDecay:
      return Visit(c->getSubExpr());
    case CK::CK_IntegralCast:
    case CK::CK_BooleanToSignedIntegral:
    case CK::CK_IntegralToBoolean:
    case CK::CK_IntegralToFloating:
    case CK::CK_FloatingToIntegral:
    case CK::CK_FloatingCast: {
      std::optional<StringRef> swiftName =
          getBuiltinTypeSwiftName(c->getType());
      if (!swiftName) {
        DLOG("Unsupported cast destination type\n");
        return false;
      }
      bool isExplicitCast = isa<clang::CStyleCastExpr>(c);
      out << *swiftName << '(';
      // Implicit casts get plain T(x) casts: trap instead of truncate
      // Explicit casts mirror C's truncation on narrowing integer conversions
      if (isExplicitCast && c->getCastKind() == CK::CK_IntegralCast)
        out << "truncatingIfNeeded: ";
      if (!Visit(c->getSubExpr()))
        return false;
      out << ')';
      return true;
    }
    default:
      DLOG("Unsupported cast kind\n");
      return false;
    }
  }
};

static Type ConcretePointeeType(Type swiftType) {
  Type nonnullType = swiftType->lookThroughSingleOptionalType();
  PointerTypeKind PTK;
  Type PointeeTy = nonnullType->getAnyPointerElementType(PTK);
  if (PointeeTy &&
      (PTK == PTK_UnsafePointer || PTK == PTK_UnsafeMutablePointer))
    return PointeeTy;
  return Type();
}

// Don't try to transform any Swift types that _SwiftifyImport doesn't know how
// to handle.
static bool
SwiftifiableSizedByPointerType(const clang::ASTContext &ctx, Type swiftType,
                               const clang::CountAttributedType *CAT) {
  Type nonnullType = swiftType->lookThroughSingleOptionalType();
  if (nonnullType->isOpaquePointer())
    return true;
  PointerTypeKind PTK;
  if (!nonnullType->getAnyPointerElementType(PTK)) {
    DLOG("Ignoring sized_by on non-pointer type\n");
    return false;
  }
  if (PTK == PTK_UnsafeRawPointer || PTK == PTK_UnsafeMutableRawPointer)
    return true;
  if (PTK != PTK_UnsafePointer && PTK != PTK_UnsafeMutablePointer) {
    DLOG("Ignoring sized_by on Autoreleasing pointer\n");
    CONDITIONAL_ASSERT(PTK == PTK_AutoreleasingUnsafeMutablePointer);
    return false;
  }
  // We have a pointer to a type with a size. Verify that it is char-sized.
  auto PtrT = CAT->getAs<clang::PointerType>();
  auto PointeeT = PtrT->getPointeeType();
  bool isByteSized = ctx.getTypeSizeInChars(PointeeT).isOne();
  if (!isByteSized)
    DLOG("Ignoring sized_by on non-byte-sized pointer\n");
  return isByteSized;
}

struct SwiftifyInfoPrinter {
  static const ssize_t SELF_PARAM_INDEX = -2;
  static const ssize_t RETURN_VALUE_INDEX = -1;
  clang::ASTContext &ctx;
  ASTContext &SwiftContext;
  llvm::raw_svector_ostream &out;
  MacroDecl &SwiftifyImportDecl;
  bool firstParam = true;
  llvm::StringMap<std::string> &typeMapping;
  bool &DiagnosedMissingNullableAsEmptySpanParam;
  bool hasNullableCountedBy = false;

protected:
  SwiftifyInfoPrinter(clang::ASTContext &ctx, ASTContext &SwiftContext,
                      llvm::raw_svector_ostream &out,
                      MacroDecl &SwiftifyImportDecl,
                      llvm::StringMap<std::string> &typeMapping,
                      bool &DiagnosedMissingNullableAsEmptySpanParam)
      : ctx(ctx), SwiftContext(SwiftContext), out(out),
        SwiftifyImportDecl(SwiftifyImportDecl), typeMapping(typeMapping),
        DiagnosedMissingNullableAsEmptySpanParam(
            DiagnosedMissingNullableAsEmptySpanParam) {}

public:
  void printTypeMapping() {
    printSeparator();
    out << "typeMappings: [";
    if (typeMapping.empty()) {
      out << ":]";
      return;
    }
    llvm::interleaveComma(typeMapping, out, [&](const auto &entry) {
      out << '"' << entry.getKey() << "\" : \"" << entry.getValue() << '"';
    });
    out << "]";
  }

  // Prints the availability of the stdlib type `DeclName` as the macro
  // parameter `ParamName`, so that wrappers using that type are not more
  // available than it is. With `PrintIfEmpty`, the parameter is printed even
  // when there is no availability info.
  void printAvailability(StringRef DeclName, StringRef ParamName,
                         bool PrintIfEmpty = false) {
    if (!hasMacroParameter(ParamName))
      return;

    ValueDecl *D = getKnownSingleDecl(SwiftContext, DeclName);
    if (!D)
      return;
    const SemanticAvailableAttributes availabilityAttrs =
        D->getSemanticAvailableAttrs(/*includingInactive=*/true);
    if (availabilityAttrs.empty() && !PrintIfEmpty)
      return; // don't print availability when targeting embedded

    printSeparator();
    out << ParamName << ": ";
    out << "\"";
    llvm::SaveAndRestore<bool> hasAvailbilitySeparatorRestore(firstParam, true);
    for (auto attr : availabilityAttrs) {
      auto platform = attr.getPlatform();
      if (!platform) continue;
      auto introducedOpt = attr.getIntroduced();
      if (!introducedOpt.has_value()) continue;
      printSeparator();
      // Use the spelling that is valid in source: prettyPlatformString would
      // give e.g. `any Apple OS` or `Mac Catalyst`.
      out << platformString(*platform) << " " << introducedOpt.value();
    }
    out << "\"";
  }

protected:
  bool hasMacroParameter(StringRef ParamName) const {
    for (auto *Param : *SwiftifyImportDecl.parameterList)
      if (Param->getArgumentName().str() == ParamName)
        return true;
    return false;
  }

  void printSeparator() {
    if (!firstParam) {
      out << ", ";
    } else {
      firstParam = false;
    }
  }
};

struct SwiftifyInfoFunctionPrinter : public SwiftifyInfoPrinter {
  ClangImporter::Implementation &Impl;
  const AbstractFunctionDecl *MappedDecl;
  /// Whether a count expression refers to a value whose type is a
  /// `swift_newtype` typedef, which isn't supported yet.
  bool hasSwiftNewtypeCount = false;

  SwiftifyInfoFunctionPrinter(clang::ASTContext &ctx, ASTContext &SwiftContext,
                              llvm::raw_svector_ostream &out,
                              MacroDecl &SwiftifyImportDecl,
                              llvm::StringMap<std::string> &typeMapping,
                              bool &DiagnosedMissingNullableAsEmptySpanParam,
                              ClangImporter::Implementation &Impl,
                              const AbstractFunctionDecl *MappedDecl)
      : SwiftifyInfoPrinter(ctx, SwiftContext, out, SwiftifyImportDecl,
                            typeMapping,
                            DiagnosedMissingNullableAsEmptySpanParam),
        Impl(Impl), MappedDecl(MappedDecl) {}

  // Whether printCountedBy supports the type of this attribute's pointer.
  bool isSupportedCountedByPointer(const clang::CountAttributedType *CAT,
                                   Type swiftType) {
    return CAT->isCountInBytes()
               ? SwiftifiableSizedByPointerType(ctx, swiftType, CAT)
               : !ConcretePointeeType(swiftType).isNull();
  }

  // Whether printCountedBy supports this attribute.
  bool canPrintCountedBy(const clang::CountAttributedType *CAT,
                         Type swiftType) {
    return isSupportedCountedByPointer(CAT, swiftType) &&
           SwiftCountExprEmitter(Impl, MappedDecl)
               .computeSwiftCountExpr(CAT->getCountExpr());
  }

  bool printCountedBy(const clang::CountAttributedType *CAT, Type swiftType,
                      ssize_t pointerIndex, bool isImplicitlyUnwrapped) {
    // Step 1: check if we support this attribute
    if (!isSupportedCountedByPointer(CAT, swiftType))
      return false;
    bool isSizedBy = CAT->isCountInBytes();
    SwiftCountExprEmitter emitter(Impl, MappedDecl);
    if (!emitter.computeSwiftCountExpr(CAT->getCountExpr())) {
      hasSwiftNewtypeCount |= emitter.usesSwiftNewtype;
      return false;
    }

    // Step 2: print - any early exit must occur before this point
    printSeparator();
    out << ".";
    if (isSizedBy)
      out << "sizedBy";
    else
      out << "countedBy";
    if (CAT->isOrNull() && hasOrNullSupport())
      out << "OrNull";
    out << "(pointer: ";
    printParamOrReturn(pointerIndex);
    out << ", ";
    out << (isSizedBy ? "size" : "count");
    out << ": \"" << emitter.str() << "\")";
    if (!CAT->isOrNull() && swiftType->isOptional() && !isImplicitlyUnwrapped)
      hasNullableCountedBy = true;
    return true;
  }

  void printNonEscaping(int idx) {
    printSeparator();
    out << ".nonescaping(pointer: ";
    printParamOrReturn(idx);
    out << ")";
  }

  void printLifetimeboundReturn(int idx, bool borrow) {
    printSeparator();
    out << ".lifetimeDependence(dependsOn: ";
    printParamOrReturn(idx);
    out << ", pointer: .return, type: ";
    out << (borrow ? ".borrow" : ".copy");
    out << ")";
  }

  void printReferenceReturn(Type swiftReturnType) {
    printSeparator();
    out << ".reference(pointer: .return)";
    refAvailabilityDecl = "Ref";
    // The macro needs to see the pointer type behind typedefs like
    // `using reference = value_type &`.
    if (swiftReturnType.getPointer() != swiftReturnType->getDesugaredType())
      registerTypeMapping(swiftReturnType);
  }

  // Makes printRefAvailability pass refAvailability, which makes the macro
  // expose a returned span as Span<[Mutable]Cell<T>>.
  void requestCellSpanReturn() { refAvailabilityDecl = "Cell"; }

  // Whether the macro can wrap C++ references in Ref<[Mutable]Cell<T>>.
  bool hasReferenceSupport() {
    return hasSwiftifyInfoCase("reference") &&
           hasMacroParameter("refAvailability");
  }

  // Whether the macro can expose returned spans as Span<[Mutable]Cell<T>>.
  bool hasCellSpanSupport() {
    return hasMacroParameter("refAvailability") &&
           getKnownSingleDecl(SwiftContext, "MutableCell");
  }

  // Ref is newer than Cell, MutableCell and Span, and Cell's availability is
  // equivalent to Span's, so this covers the whole wrapper. It is printed even
  // without availability info, since it also selects the Cell-based wrapper.
  void printRefAvailability() {
    if (!refAvailabilityDecl.empty())
      printAvailability(refAvailabilityDecl, "refAvailability",
                        /*PrintIfEmpty=*/true);
  }

  bool registerStdSpanTypeMapping(Type swiftType, const clang::QualType clangType) {
    if (isStdSpanType(clangType)) {
      registerTypeMapping(swiftType);
      return true;
    }
    return false;
  }

  void printNullableAsEmptySpan() {
    if (!hasMacroParameter("nullableAsEmptySpan")) {
      if (DiagnosedMissingNullableAsEmptySpanParam ||
          // Don't warn when it has no impact on the result.
          !hasNullableCountedBy)
        return;
      DiagnosedMissingNullableAsEmptySpanParam = true;
      SwiftContext.Diags.diagnose(
          SourceLoc(), diag::swiftify_nullable_as_empty_span_param_missing);
      return;
    }
    printSeparator();
    out << "nullableAsEmptySpan: true";
  }

private:
  // Lets the macro see through the type alias that `swiftType` is spelled with.
  void registerTypeMapping(Type swiftType) {
    typeMapping.try_emplace(swiftType->getString(),
                            swiftType->getDesugaredType()->getString());
  }

  void printParamOrReturn(ssize_t pointerIndex) {
    if (pointerIndex == SELF_PARAM_INDEX)
      out << ".self";
    else if (pointerIndex == RETURN_VALUE_INDEX)
      out << ".return";
    else
      out << ".param(" << pointerIndex + 1 << ")";
  }

  std::optional<bool> hasOrNullSupportCached = std::nullopt;
  bool hasOrNullSupport() {
    if (!hasOrNullSupportCached.has_value())
      hasOrNullSupportCached = hasSwiftifyInfoCase("countedByOrNull");
    return hasOrNullSupportCached.value();
  }

  bool hasSwiftifyInfoCase(StringRef CaseName) {
    auto *D = getKnownSingleDecl(SwiftContext, "_SwiftifyInfo");
    auto *Enum = dyn_cast_or_null<EnumDecl>(D);
    if (!Enum)
      return false;
    for (auto *Element :
         Enum->lookupDirect(SwiftContext.getIdentifier(CaseName))) {
      if (isa<EnumElementDecl>(Element))
        return true;
    }
    return false;
  }

  // The stdlib type whose availability is passed as refAvailability, if any.
  StringRef refAvailabilityDecl;
};

// Searches for template instantiations that are not behind type aliases.
// FIXME: make sure the generated code compiles for template
// instantiations that are not behind type aliases.
struct UnaliasedInstantiationVisitor
    : clang::RecursiveASTVisitor<UnaliasedInstantiationVisitor> {
  bool hasUnaliasedInstantiation = false;

  bool TraverseTypedefType(const clang::TypedefType *, bool TraverseQualifier) {
    return true;
  }

  bool
  VisitTemplateSpecializationType(const clang::TemplateSpecializationType *) {
    hasUnaliasedInstantiation = true;
    DLOG("Signature contains raw template, skipping\n");
    return false;
  }

  bool VisitRecordType(const clang::RecordType *RT) {
    if (isa_and_nonnull<clang::ClassTemplateSpecializationDecl>(
            RT->getDecl())) {
      hasUnaliasedInstantiation = true;
      DLOG("Signature contains raw template, skipping\n");
      return false;
    }
    return true;
  }

  static bool checkTemplates(clang::QualType clangType, bool hasLifetime,
                             bool isStdSpan) {
    if (hasLifetime && isStdSpan) {
      // std::span is transformed to Swift Span, so the std::span template
      // instantiation won't show up in the macro expansion's signature. The
      // element type still needs to be checked.
      auto getTemplateArg = [](clang::QualType Ty) {
        const auto *STTPT = Ty->getAs<clang::SubstTemplateTypeParmType>();
        if (!STTPT)
          return clang::QualType();
        const auto *RT =
            dyn_cast<clang::RecordType>(STTPT->getReplacementType());
        if (!RT)
          return clang::QualType();
        const auto *CD =
            dyn_cast<clang::ClassTemplateSpecializationDecl>(RT->getDecl());
        if (!CD)
          return clang::QualType();
        auto Args = CD->getTemplateArgs().asArray();
        return Args[0].getAsType();
      };
      if (const auto *TST =
              clangType->getAs<clang::TemplateSpecializationType>())
        clangType = TST->template_arguments()[0].getAsType();
      else if (clang::QualType ArgTy = getTemplateArg(clangType);
               !ArgTy.isNull()) {
        clangType = ArgTy;
      } else {
        assert(0 && "unknown std::span representation");
        return true;
      }
    }
    UnaliasedInstantiationVisitor checker;
    checker.TraverseType(clangType);
    return checker.hasUnaliasedInstantiation;
  }
};

static const clang::Decl *getTemplateInstantiation(const clang::Decl *D) {
  if (auto FuncD = dyn_cast<clang::FunctionDecl>(D)) {
    return FuncD->getTemplateInstantiationPattern();
  }
  if (auto RecordD = dyn_cast<clang::CXXRecordDecl>(D)) {
    return RecordD->getTemplateInstantiationPattern();
  }
  if (auto EnumD = dyn_cast<clang::EnumDecl>(D)) {
    return EnumD->getTemplateInstantiationPattern();
  }
  if (auto VarD = dyn_cast<clang::VarDecl>(D)) {
    return VarD->getTemplateInstantiationPattern();
  }
  return nullptr;
}

static clang::Module *getOwningModule(const clang::Decl *ClangDecl) {
  std::optional<clang::Module *> M;
  if (const auto *Instance = getTemplateInstantiation(ClangDecl)) {
    M = importer::getClangSubmoduleForDecl(Instance, true);
  } else {
    M = importer::getClangSubmoduleForDecl(ClangDecl, true);
  }
  if (M) {
    // the inner value can be null, so flatten it
    return M.value();
  }
  return nullptr;
}

struct ForwardDeclaredConcreteTypeVisitor : public TypeWalker {
  bool hasForwardDeclaredConcreteType = false;
  const clang::Module *Owner;

  explicit ForwardDeclaredConcreteTypeVisitor(const clang::Module *Owner)
      : Owner(Owner){};

  Action walkToTypePre(Type ty) override {
    DLOG("Walking type:\n");
    LLVM_DEBUG(DUMP(ty));

    auto *Nom = ty->getAnyNominal();
    if (!Nom) {
      return Action::Continue;
    }

    const clang::Decl *ClangDecl = Nom->getClangDecl();
    if (!ClangDecl) {
      return Action::Continue;
    }

    auto TD = dyn_cast<clang::TagDecl>(ClangDecl);
    if (!TD) {
      return Action::Continue;
    }

    const clang::Module *M = getOwningModule(ClangDecl);
    if (!M) {
      DLOG("Concrete type is in bridging header, which is always imported\n");
      return Action::Continue;
    }

    if (!Owner) {
      hasForwardDeclaredConcreteType = true;
      DLOG("Imported signature contains concrete type not available in bridging header, skipping\n");
      if (const clang::TagDecl *Def = TD->getDefinition())
        LLVM_DEBUG(DUMP(Def));
      return Action::Stop;
    }
    if (!Owner->isModuleVisible(M)) {
      hasForwardDeclaredConcreteType = true;
      DLOG("Imported signature contains concrete type not available in clang module, skipping\n");
      if (const clang::TagDecl *Def = TD->getDefinition())
        LLVM_DEBUG(DUMP(Def));
      return Action::Stop;
    }

    return Action::Continue;
  }

  bool IsIncompatibleImport(Type SwiftTy, clang::QualType ClangTy) {
    DLOG_SCOPE("Checking compatibility of type: " << ClangTy << "\n");
    SwiftTy.walk(*this);
    return hasForwardDeclaredConcreteType;
  }
};

// until CountAttributedType::getAttributeName lands in our LLVM branch
static StringRef getAttributeName(const clang::CountAttributedType *CAT) {
  switch (CAT->getKind()) {
    case clang::CountAttributedType::CountedBy:
      return "__counted_by";
    case clang::CountAttributedType::CountedByOrNull:
      return "__counted_by_or_null";
    case clang::CountAttributedType::SizedBy:
      return "__sized_by";
    case clang::CountAttributedType::SizedByOrNull:
      return "__sized_by_or_null";
    case clang::CountAttributedType::EndedBy:
      llvm_unreachable("CountAttributedType cannot be ended_by");
  }
  llvm_unreachable("covered switch");
}

static bool wouldBeIllegalInitializer(const AbstractFunctionDecl *MappedDecl) {
  if (!isa<ConstructorDecl>(MappedDecl))
    return false;
  const auto *Parent = MappedDecl->getParent();
  if (const auto *Ext = dyn_cast<ExtensionDecl>(Parent)) {
    Parent = Ext->getExtendedNominal();
  }
  const auto *ParentClass = dyn_cast<ClassDecl>(Parent);
  if (!ParentClass)
    return false;

  return ParentClass->getForeignClassKind() != ClassDecl::ForeignKind::Normal;
}

template <typename T>
static bool
getFirstImplicitObjectParamAnnotation(const clang::ObjCMethodDecl *D) {
  return false; // Only C++ methods have implicit params
}

static bool shouldSkipModule(ModuleDecl *M) {
  if (M->isClangBridgingHeaderImportModule()) {
    DLOG("is from bridging header (or C++ namespace)\n");
    return false;
  }

  if (M->getImplicitImportInfo().StdlibKind != ImplicitStdlibKind::Stdlib) {
    DLOG("module " << M->getNameStr() << " does not import stdlib\n");
    return true;
  }

  return false;
}
} // namespace

template<typename T>
static bool swiftifyImpl(ClangImporter::Implementation &Self,
                         SwiftifyInfoFunctionPrinter &printer,
                         const AbstractFunctionDecl *MappedDecl,
                         const T *ClangDecl) {
  DLOG_SCOPE("Checking '" << *ClangDecl << "' for bounds and lifetime info\n");

  if (hasSwiftAttribute(ClangDecl, {"no_safe_wrapper"})) {
    DLOG("skipping function with no_safe_wrapper\n");
    return false;
  }

  if (shouldSkipModule(MappedDecl->getParentModule()))
    return false;

  // FIXME: for private macro generated functions we do not serialize the
  // SILFunction's body anywhere triggering assertions.
  if (ClangDecl->getAccess() == clang::AS_protected ||
      ClangDecl->getAccess() == clang::AS_private)
    return false;

  if (ClangDecl->isImplicit()) {
    DLOG("implicit functions lack lifetime and bounds info\n");
    return false;
  }

  const clang::Module *OwningModule = getOwningModule(ClangDecl);
  bool IsInBridgingHeader = MappedDecl->getModuleContext()->isClangBridgingHeaderImportModule();
  ASSERT(OwningModule || IsInBridgingHeader);
  ForwardDeclaredConcreteTypeVisitor CheckForwardDecls(OwningModule);

  if (wouldBeIllegalInitializer(MappedDecl)) {
    DLOG("illegal initializer\n");
    return false;
  }

  // We only attach the macro if it will produce an overload. Any __counted_by
  // will produce an overload, since UnsafeBufferPointer is still an improvement
  // over UnsafePointer, but std::span will only produce an overload if it also
  // has lifetime information, since std::span already contains bounds info.
  bool attachMacro = false;
  {

    auto isNonEscapable = [&Self](clang::QualType ty) {
      // We only care whether it's _known_ ~Escapable, because it affects
      // lifetime info requirements.
      return evaluateOrDefault(Self.SwiftContext.evaluator,
                               ClangTypeEscapability({ty.getTypePtr(), &Self}),
                               CxxEscapability::Escapable) ==
             CxxEscapability::NonEscapable;
    };

    auto dependsOnClass = [](const ParamDecl *fromParam) {
      return fromParam->getInterfaceType()->isAnyClassReferenceType();
    };
    clang::QualType clangReturnTy = ClangDecl->getReturnType();
    bool returnIsStdSpan = isStdSpanType(clangReturnTy);
    auto *CAT = clangReturnTy->getAs<clang::CountAttributedType>();
    bool returnHasBoundsInfo = returnIsStdSpan || CAT != nullptr;
    bool returnValueIsNonEscapable = isNonEscapable(clangReturnTy);

    Type swiftReturnTy;
    if (const auto *funcDecl = dyn_cast<FuncDecl>(MappedDecl))
      swiftReturnTy = funcDecl->getResultInterfaceType();
    else if (const auto *ctorDecl = dyn_cast<ConstructorDecl>(MappedDecl))
      swiftReturnTy = ctorDecl->getResultInterfaceType();
    else
      ABORT("Unexpected AbstractFunctionDecl subclass.");

    // A C++ lvalue reference imported as Unsafe[Mutable]Pointer<T> can be
    // wrapped in Ref<[Mutable]Cell<T>> if it has lifetime info. Functions
    // returning a reference that are imported as initializers return a copy,
    // so only plain functions qualify.
    bool returnIsReference = false;
    if (isa<FuncDecl>(MappedDecl) && clangReturnTy->isLValueReferenceType()) {
      if (!Self.SwiftContext.LangOpts.hasFeature(Feature::Cells))
        DLOG("Reference return value needs the Cells feature\n");
      else if (ConcretePointeeType(swiftReturnTy).isNull())
        DLOG("Reference return value not imported as a pointer\n");
      else if (isNonEscapable(clangReturnTy->getPointeeType()))
        DLOG("Reference to ~Escapable type cannot be stored in a Cell\n");
      else if (cast<clang::FunctionDecl>(ClangDecl)->isOverloadedOperator())
        // The operator functions are hidden behind subscripts and operators.
        DLOG("Reference returned by an overloaded operator\n");
      else if (!printer.hasReferenceSupport())
        DLOG("_SwiftifyImport does not support references\n");
      else
        returnIsReference = true;
      // Clang rejects nullability on references, and API notes cannot add it.
      ASSERT(!returnIsReference || !swiftReturnTy->getOptionalObjectType());
    }
    bool returnValueCanBeNonEscapable =
        returnValueIsNonEscapable || returnHasBoundsInfo || returnIsReference;

    const bool LegacyLifetimebound =
        Self.SwiftContext.LangOpts.hasFeature(Feature::SafeInteropWrappers);
    // Outside the legacy SafeInteropWrappers mode, a returned std::span or
    // __counted_by pointer is exposed as Span<[Mutable]Cell<T>>, since C++ may
    // mutate the elements through aliases while the span is alive. Functions
    // imported as initializers cannot bind the result to a variable.
    bool returnIsCellSpan = false;
    if (!LegacyLifetimebound && isa<FuncDecl>(MappedDecl) &&
        Self.SwiftContext.LangOpts.hasFeature(Feature::Cells) &&
        (returnIsStdSpan || (CAT && !CAT->isCountInBytes()))) {
      clang::QualType elementTy;
      if (returnIsStdSpan)
        elementTy = getStdSpanElementType(clangReturnTy);
      else if (printer.canPrintCountedBy(CAT, swiftReturnTy))
        elementTy = clangReturnTy->getPointeeType();
      if (elementTy.isNull())
        DLOG("Returned span cannot be wrapped\n");
      else if (isNonEscapable(elementTy))
        DLOG("~Escapable elements cannot be stored in a Cell\n");
      else if (!printer.hasCellSpanSupport())
        DLOG("_SwiftifyImport does not support Cell spans\n");
      else
        returnIsCellSpan = true;
    }
    // Outside the legacy mode, lifetimebound is only supported for return
    // values wrapped in cells.
    const bool LifetimeboundSupported =
        LegacyLifetimebound || returnIsCellSpan || returnIsReference;

    bool returnHasLifetimeInfo = false;
    if (getFirstImplicitObjectParamAnnotation<clang::LifetimeBoundAttr>(
            ClangDecl)) {
      DLOG("Found lifetimebound attribute on implicit 'this'\n");
      if (LifetimeboundSupported) {
        if (!dependsOnClass(
                MappedDecl->getImplicitSelfDecl(/*createIfNeeded*/ true))) {
          if (returnValueCanBeNonEscapable) {
            printer.printLifetimeboundReturn(
                SwiftifyInfoPrinter::SELF_PARAM_INDEX, true);
            returnHasLifetimeInfo = true;
          } else {
            DLOG("lifetimebound ignored because return value is escapable");
          }
        } else if (!LegacyLifetimebound) {
          DLOG("lifetimebound on a class - skipping\n");
          return false;
        } else {
          DLOG("lifetimebound ignored because it depends on a class\n");
        }
      } else {
        DLOG("lifetimebound not yet supported by stable feature-set - "
             "skipping\n");
        return false;
      }
    }

    bool isClangInstanceMethod =
        (isa<clang::CXXMethodDecl>(ClangDecl) &&
         !isa<clang::CXXConstructorDecl>(ClangDecl) &&
         cast<clang::CXXMethodDecl>(ClangDecl)->isInstance()) ||
        (isa<clang::ObjCMethodDecl>(ClangDecl) &&
         cast<clang::ObjCMethodDecl>(ClangDecl)->isInstanceMethod());

    size_t swiftNumParams = MappedDecl->getParameters()->size();
    if (MappedDecl->isInstanceMember() && !isClangInstanceMethod) {
      ASSERT(MappedDecl->isImportAsInstanceMember());
      swiftNumParams += 1;
    }
    if (ClangDecl->param_size() != swiftNumParams) {
      DLOG("mismatching parameter lists");
      assert(
          ClangDecl->isVariadic() ||
          MappedDecl->getForeignErrorConvention().has_value() ||
          MappedDecl->getForeignAsyncConvention().has_value() ||
          (swiftNumParams == 1 &&
           MappedDecl->getParameters()->get(0)->getInterfaceType()->isVoid()));
      return false;
    }

    for (auto [index, clangParam] : llvm::enumerate(ClangDecl->parameters())) {
      clang::QualType clangParamTy = clangParam->getType();
      DLOG_SCOPE("Checking parameter '" << *clangParam << "' with type '"
                                        << clangParamTy << "'\n");
      std::optional<size_t> swiftIndex = getSwiftParamIndex(MappedDecl, index);
      int mappedIndex = swiftIndex ? static_cast<int>(*swiftIndex)
                                   : SwiftifyInfoPrinter::SELF_PARAM_INDEX;
      const ParamDecl *swiftParam = nullptr;
      if (mappedIndex == SwiftifyInfoPrinter::SELF_PARAM_INDEX) {
        swiftParam = MappedDecl->getImplicitSelfDecl(/*createIfNeeded*/true);
      } else {
        swiftParam = MappedDecl->getParameters()->get(mappedIndex);
      }
      ASSERT(swiftParam);
      Type swiftParamTy = swiftParam->getInterfaceType();

      if (CheckForwardDecls.IsIncompatibleImport(swiftParamTy, clangParamTy))
        return false;

      bool paramHasBoundsInfo = false;
      auto *CAT = clangParamTy->getAs<clang::CountAttributedType>();
      if (CAT && mappedIndex == SwiftifyInfoPrinter::SELF_PARAM_INDEX) {
        Self.diagnose(HeaderLoc(clangParam->getLocation()),
                 diag::warn_clang_ignored_bounds_on_self, getAttributeName(CAT));
        auto swiftName = ClangDecl->template getAttr<clang::SwiftNameAttr>();
        ASSERT(swiftName &&
               "free function mapped to instance method without swift_name??");
        Self.diagnose(HeaderLoc(swiftName->getLocation()),
                 diag::note_swift_name_instance_method);
      } else if (CAT && printer.printCountedBy(
                            CAT, swiftParamTy, mappedIndex,
                            swiftParam->isImplicitlyUnwrappedOptional())) {
        DLOG("Found bounds info '" << clangParamTy << "'\n");
        attachMacro = paramHasBoundsInfo = true;
      }
      bool paramIsStdSpan =
          printer.registerStdSpanTypeMapping(swiftParamTy, clangParamTy);
      paramHasBoundsInfo |= paramIsStdSpan;

      bool paramHasLifetimeInfo = false;
      if (clangParam->template hasAttr<clang::NoEscapeAttr>()) {
        DLOG("Found noescape attribute\n");
        printer.printNonEscaping(mappedIndex);
        paramHasLifetimeInfo = true;
      }
      if (clangParam->template hasAttr<clang::LifetimeBoundAttr>()) {
        if (!LifetimeboundSupported) {
          DLOG("lifetimebound not yet supported by stable feature-set - "
               "skipping\n");
          return false;
        }
        DLOG("Found lifetimebound attribute\n");
        if (!dependsOnClass(swiftParam)) {
          if (returnValueCanBeNonEscapable) {
            // If this parameter has bounds info we will tranform it into a
            // Span, so then it will no longer be Escapable.
            bool willBeEscapable =
                !isNonEscapable(clangParamTy) &&
                (!paramHasBoundsInfo ||
                 mappedIndex == SwiftifyInfoPrinter::SELF_PARAM_INDEX);
            printer.printLifetimeboundReturn(mappedIndex, willBeEscapable);
            paramHasLifetimeInfo = true;
            returnHasLifetimeInfo = true;
          } else {
            DLOG("lifetimebound ignored because return value is escapable\n");
          }
        } else if (!LegacyLifetimebound) {
          DLOG("lifetimebound on a class - skipping\n");
          return false;
        } else {
          DLOG("lifetimebound ignored because it depends on a class\n");
        }
      }
      if (UnaliasedInstantiationVisitor::checkTemplates(
              clangParamTy, paramHasLifetimeInfo, paramIsStdSpan)) {
        return false;
      }
      if (paramIsStdSpan && paramHasLifetimeInfo) {
        DLOG("Found both std::span and lifetime info\n");
        attachMacro = true;
      }
    }
    if (!returnHasLifetimeInfo && returnValueIsNonEscapable) {
      DLOG("~Escapable return value without lifetime info\n");
      return false;
    }

    if (UnaliasedInstantiationVisitor::checkTemplates(
            clangReturnTy, returnHasLifetimeInfo, returnIsStdSpan)) {
      return false;
    }
    if (returnIsStdSpan && returnHasLifetimeInfo) {
      DLOG("Found both std::span and lifetime info for return value\n");
      attachMacro = true;
    }
    if (returnIsReference && returnHasLifetimeInfo) {
      DLOG("Found both reference and lifetime info for return value\n");
      printer.printReferenceReturn(swiftReturnTy);
      attachMacro = true;
    }
    if (returnIsCellSpan && returnHasLifetimeInfo)
      printer.requestCellSpanReturn();

    if (CheckForwardDecls.IsIncompatibleImport(swiftReturnTy, clangReturnTy))
      return false;
    (void)printer.registerStdSpanTypeMapping(
        swiftReturnTy, clangReturnTy);
    if (CAT && printer.printCountedBy(
                   CAT, swiftReturnTy, SwiftifyInfoPrinter::RETURN_VALUE_INDEX,
                   MappedDecl->isImplicitlyUnwrappedOptional())) {
      DLOG("Found bounds info '" << clang::QualType(CAT, 0)
                                 << "' on return value\n");
      attachMacro = true;
    }
  }
  // Don't generate a wrapper at all if a count expression refers to a
  // `swift_newtype` value. A wrapper without that count would expose the
  // pointer unsafely, and adding the count once `swift_newtype` is supported
  // would change the wrapper's signature, which would be source breaking.
  if (printer.hasSwiftNewtypeCount) {
    DLOG("Count expression refers to a swift_newtype value\n");
    return false;
  }
  return attachMacro;
}

static bool diagnoseMissingMacroPlugin(ASTContext &SwiftContext,
                                       StringRef MacroName,
                                       Decl *MappedDecl) {
  ExternalMacroDefinitionRequest request{
      &SwiftContext, SwiftContext.getIdentifier("SwiftMacros"),
      SwiftContext.getIdentifier(MacroName)};
  auto externalDef =
      evaluateOrDefault(SwiftContext.evaluator, request,
                        ExternalMacroDefinition::error("failed request"));
  if (externalDef.isError()) {
    auto &diags = SwiftContext.Diags;
    auto didSuppressWarnings = diags.getSuppressWarnings();
    // We are highly likely parsing a textual interface, where warnings are
    // silenced. Make sure this warning gets emitted anyways.
    diags.setSuppressWarnings(false);
    SWIFT_DEFER { diags.setSuppressWarnings(didSuppressWarnings); };
    diags.diagnose(MappedDecl, diag::macro_on_import_not_loadable, MacroName);
    return true;
  }

  return false;
}

void ClangImporter::Implementation::swiftify(AbstractFunctionDecl *MappedDecl) {
  if (SwiftContext.LangOpts.DisableSafeInteropWrappers)
    return;
  // Functions imported as property accessors (`swift_name("getter:...")`)
  // cannot get a peer overload.
  if (isa<AccessorDecl>(MappedDecl))
    return;
  const clang::Decl *ClangDecl = MappedDecl->getClangDecl();

  if (ClangDecl && ClangDecl->isImplicit()) {
    if (auto *F = dyn_cast<FuncDecl>(MappedDecl)) {
      if (const FuncDecl *Orig = getOriginalForVirtualThunk(F)) {
        DLOG("Remapping virtual thunk to original clang decl\n");
        ClangDecl = Orig->getClangDecl();
      }
    }
  }

  auto ClangFuncDecl = dyn_cast_or_null<clang::FunctionDecl>(ClangDecl);
  auto ClangObjCMethodDecl = dyn_cast_or_null<clang::ObjCMethodDecl>(ClangDecl);
  if (!ClangFuncDecl && !ClangObjCMethodDecl)
    return;
  ASSERT(!ClangFuncDecl || !ClangObjCMethodDecl);

  // Protocol requirements cannot get a safe wrapper yet, because wrappers have
  // to be `final` and protocol members cannot be `final`.
  if (isa<ProtocolDecl>(MappedDecl->getParent()))
    return;
  // The importer also copies a protocol's requirements onto each conforming
  // class. Such a copy is a member of the Swift class, so the check above
  // cannot tell that it originally comes from a protocol, but its Clang decl
  // is still the protocol's method. A copy could get a `final` wrapper like any
  // class method, but swiftifyImpl takes the owning module from the Clang decl,
  // i.e. the protocol's module rather than the class's module where the wrapper
  // would live. Check the Clang decl to skip those copies until that is fixed.
  // FIXME: support safe wrappers for protocol requirements copied onto classes.
  if (ClangObjCMethodDecl &&
      isa<clang::ObjCProtocolDecl>(ClangObjCMethodDecl->getDeclContext())) {
    DLOG("ObjC protocol requirement (possibly mirrored onto a class); "
         "protocols are not supported yet\n");
    return;
  }
  // ObjC methods from categories and class extensions are imported into an
  // extension that the importer synthesizes for the category and marks @objc
  // (VisitObjCCategoryDecl). Thus, Swift would try to expose the wrapper to
  // ObjC and fail, since its parameter types cannot be represented in
  // Objective-C.
  // FIXME: mark wrappers in such extensions @nonobjc instead of skipping them.
  if (ClangObjCMethodDecl && isa<ExtensionDecl>(MappedDecl->getDeclContext())) {
    DLOG("ObjC method in an extension; not supported yet\n");
    return;
  }

  MacroDecl *SwiftifyImportDecl = dyn_cast_or_null<MacroDecl>(getKnownSingleDecl(SwiftContext, "_SwiftifyImport"));
  if (!SwiftifyImportDecl) {
    DLOG("_SwiftifyImport macro not found\n");
    return;
  }

  // A method that overrides a virtual method needs no wrapper of its own if it
  // inherits one: the base class wrapper calls the virtual method, so it already
  // dispatches to this override, and a second wrapper here would only add an
  // overload that cannot be resolved against the inherited one.
  //
  // The wrapper is only inherited when the C++ base class is imported as the
  // Swift superclass. Reached any other way - through a value type base, or a
  // base that is not the primary one - the base class wrapper is cloned rather
  // than inherited and cannot be called, so this override does need its own. Ask
  // for the primary superclass in Clang terms rather than looking at the Swift
  // superclass, which is not necessarily set up yet while importing a member.
  if (auto *CxxMethod = dyn_cast<clang::CXXMethodDecl>(ClangDecl)) {
    auto primarySuperclassOf = [&](const clang::CXXRecordDecl *Record) {
      return evaluateOrDefault(SwiftContext.evaluator,
                               ForeignReferenceTypeInfoRequest({Record}), {})
          .getPrimarySuperclass();
    };
    if (CxxMethod->size_overridden_methods() > 0) {
      llvm::SmallPtrSet<const clang::CXXRecordDecl *, 16> SuperClasses;
      for (auto *Super = primarySuperclassOf(CxxMethod->getParent()); Super;
           Super = primarySuperclassOf(Super)) {
        SuperClasses.insert(Super->getCanonicalDecl());
      }
      if (SuperClasses.size() > 0) {
        for (auto *Overridden : CxxMethod->overridden_methods()) {
          if (SuperClasses.count(Overridden->getParent()->getCanonicalDecl())) {
            // FIXME: We should still generate a safe wrapper if the superclass
            // is missing one, or if this one would produce a different
            // signature.
            DLOG("Inherits the wrapper of an overridden virtual method, which "
                 "dispatches here\n");
            return;
          }
        }
      }
    }
  }

  // For projects adopting SafeInteropWrappers we preserve the original
  // Optional-propagating signature unless they opt-in to the new one.
  const bool LegacyOptionalRequested =
      SwiftContext.LangOpts.hasFeature(Feature::SafeInteropWrappers) &&
      !SwiftContext.LangOpts.hasFeature(
          Feature::SafeInteropWrappersNullAsEmptySpan);

  llvm::SmallString<128> MacroString;
  {
    llvm::raw_svector_ostream out(MacroString);
    out << "@_SwiftifyImport(";

    llvm::StringMap<std::string> typeMapping;
    SwiftifyInfoFunctionPrinter printer(
        getClangASTContext(), SwiftContext, out, *SwiftifyImportDecl,
        typeMapping, DiagnosedMissingNullableAsEmptySpanParam, *this,
        MappedDecl);
    bool foundInfo = ClangFuncDecl ?
      swiftifyImpl(*this, printer, MappedDecl, ClangFuncDecl) :
      swiftifyImpl(*this, printer, MappedDecl, ClangObjCMethodDecl);
    if (!foundInfo) {
      DLOG("No relevant bounds or lifetime info found\n");
      return;
    }
    printer.printAvailability("Span", "spanAvailability");
    printer.printTypeMapping();
    if (!LegacyOptionalRequested) {
      printer.printNullableAsEmptySpan();
    }
    printer.printRefAvailability();
    out << ")";
  }

  if (diagnoseMissingMacroPlugin(SwiftContext, "_SwiftifyImport", MappedDecl))
    return;

  DLOG("Attaching safe interop macro: " << MacroString << "\n");
  if (const clang::RawComment *raw =
          getClangASTContext().getRawCommentForAnyRedecl(ClangDecl)) {
    // swift::RawDocCommentAttr doesn't contain its text directly, but instead
    // references the source range of the parsed comment. Instead of creating
    // a new source file just to parse the doc comment, we can add the
    // comment to the macro invocation attribute, which the macro has access
    // to. Waiting until we know that the macro will be attached before
    // emitting the comment to the string, despite the comment occurring
    // first, avoids copying a bunch of potentially long comments for nodes
    // that don't end up with wrappers.
    auto commentString =
        raw->getRawText(getClangASTContext().getSourceManager());
    importNontrivialAttribute(MappedDecl,
                              (commentString + "\n" + MacroString).str());
  } else {
    importNontrivialAttribute(MappedDecl, MacroString);
  }
}

