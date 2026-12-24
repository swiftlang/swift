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
#include "swift/AST/Expr.h"
#include "swift/AST/Import.h"
#include "swift/AST/InternalMacro.h"
#include "swift/AST/MacroDeclaration.h"
#include "swift/AST/MacroDefinition.h"
#include "swift/AST/ParameterList.h"
#include "swift/AST/TypeCheckRequests.h"
#include "swift/AST/TypeRepr.h"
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
#include "clang/AST/TypeBase.h"
#include "clang/Basic/Module.h"
#include "clang/Sema/Overload.h"
#include "llvm/ADT/STLExtras.h"
#include "llvm/ADT/SmallPtrSet.h"
#include "llvm/ADT/StringRef.h"
#include "llvm/ADT/StringSet.h"
#include "llvm/Support/raw_ostream.h"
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

/// The element type of the `std::span` \p clangType, with the type aliases it
/// is written with. Swift source can name an alias but not the template
/// instantiation behind it.
static clang::QualType
getStdSpanElementTypeAsWritten(const clang::ASTContext &ctx,
                               clang::QualType clangType) {
  clang::QualType element = getStdSpanElementType(clangType);
  if (element.isNull())
    return element;
  const auto *written = clangType->getAs<clang::TemplateSpecializationType>();
  if (!written || written->template_arguments().empty())
    return element;
  // The arguments of an alias template are not those of `std::span`.
  const clang::TemplateArgument &argument = written->template_arguments()[0];
  if (argument.getKind() != clang::TemplateArgument::Type ||
      !ctx.hasSameType(argument.getAsType(), element))
    return element;
  return argument.getAsType();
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

/// Escape an imported C identifier for use in generated Swift source, wrapping
/// Swift keywords (e.g. a C parameter named `guard`) in backticks.
static std::string escapeSwiftIdentifier(Identifier name) {
  std::string result;
  llvm::raw_string_ostream os(result);
  printIdentifierEscapingIfNeeded(name.str(), os);
  return result;
}

static void
printSwiftIdentifier(Identifier name, llvm::raw_ostream &os,
                     PrintNameContext context = PrintNameContext::Normal) {
  printIdentifierEscapingIfNeeded(name.str(), os, context);
}

// Walks a clang `Expr` tree that appears as a `__counted_by` /
// `__sized_by` count expression and emits an equivalent Swift expression.
// FIXME: once we abort instead of ignoring untranslatable count expressions
// we should be able to emit straight to the target ostream instead of
// collecting it into a temporary string.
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
        out << *swiftTypeNameForCanonicalCType << '(';
        printIdentifierEscapingIfNeeded(e->getDecl()->getName(), out);
        out << ')';
        return true;
      }
    printIdentifierEscapingIfNeeded(e->getDecl()->getName(), out);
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

/// Bounds and lifetime facts about a clang parameter or return type that can
/// be read from the clang AST alone, shared by the `_SwiftifyImport` and
/// `_AddSafeFFImplPeer` generators.
/// FIXME: generalize to also take care of std::span
struct ClangBoundsInfo {
  /// The `__counted_by` / `__sized_by` annotation on the type, if any. Its
  /// count expression is not guaranteed to be expressible in Swift.
  const clang::CountAttributedType *CAT;
  /// Construct a (Mutable)(Raw)Span rather than a buffer pointer.
  bool nonescaping;

private:
  ClangBoundsInfo(const clang::CountAttributedType *CAT)
      : CAT(CAT), nonescaping(false) {}

public:
  static ClangBoundsInfo forReturn(clang::QualType ty) {
    return {ty->getAs<clang::CountAttributedType>()};
  }
  static ClangBoundsInfo forParam(const clang::ParmVarDecl *param) {
    ClangBoundsInfo info(param->getType()->getAs<clang::CountAttributedType>());
    info.nonescaping = isNoEscapeParam(param);
    return info;
  }

  /// Emit the bound (an element count for `__counted_by`, a byte size for
  /// `__sized_by`) as a Swift expression. Currently only used by SafeFFImpl's
  /// C entry point, which is only generated after deriveParamInfo has checked
  /// that every count can be expressed in Swift, so this should never fail.
  /// \p MappedDecl is the imported function whose parameters the count
  /// expression refers to.
  void emitBoundsExpr(ClangImporter::Implementation &Impl,
                      const AbstractFunctionDecl *MappedDecl,
                      llvm::raw_ostream &os) const {
    ASSERT(hasBoundsAnnotation());
    SwiftCountExprEmitter emitter(Impl, MappedDecl);
    bool emitted = emitter.computeSwiftCountExpr(CAT->getCountExpr());
    ASSERT(emitted && "count expression is not expressible in Swift");
    (void)emitted;
    os << emitter.str();
  }

  /// If the cound expr (ignoring implicit casts) is a reference to a single
  /// parameter, return that parameter's index. Any parameter identified by
  /// this function will be dropped from the safe signature.
  std::optional<unsigned> getReferencedParamIndex() const {
    if (!CAT)
      return std::nullopt;
    clang::Expr *expr = CAT->getCountExpr()->IgnoreImpCasts();
    const auto *declRef = dyn_cast<clang::DeclRefExpr>(expr);
    if (!declRef)
      return std::nullopt;
    const auto *param = dyn_cast<clang::ParmVarDecl>(declRef->getDecl());
    if (!param)
      return std::nullopt;
    return param->getFunctionScopeIndex();
  }

  bool hasBoundsAnnotation() const { return CAT != nullptr; }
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

// Whether a pointer of type \p swiftType with this attribute can be
// transformed into a buffer pointer or span.
static bool isSupportedCountedByPointer(const clang::ASTContext &ctx,
                                        const clang::CountAttributedType *CAT,
                                        Type swiftType) {
  return CAT->isCountInBytes()
             ? SwiftifiableSizedByPointerType(ctx, swiftType, CAT)
             : !ConcretePointeeType(swiftType).isNull();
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

  // Whether printCountedBy supports this attribute.
  bool canPrintCountedBy(const clang::CountAttributedType *CAT,
                         Type swiftType) {
    return isSupportedCountedByPointer(ctx, CAT, swiftType) &&
           SwiftCountExprEmitter(Impl, MappedDecl)
               .computeSwiftCountExpr(CAT->getCountExpr());
  }

  bool printCountedBy(const clang::CountAttributedType *CAT, Type swiftType,
                      ssize_t pointerIndex, bool isImplicitlyUnwrapped) {
    // Step 1: check if we support this attribute
    if (!isSupportedCountedByPointer(ctx, CAT, swiftType))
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
    // `using reference = value_type &`. It looks through the Optional of a
    // nullable pointer itself, since the Optional may be spelled `T!`.
    Type pointerType = swiftReturnType->lookThroughSingleOptionalType();
    if (pointerType.getPointer() != pointerType->getDesugaredType())
      registerTypeMapping(pointerType);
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

  // Whether the macro can expose span parameters as Span<[Mutable]Cell<T>>.
  bool hasCellSpanParamSupport() {
    return hasSwiftifyInfoCase("cellSpan") && hasCellSpanSupport();
  }

  void printCellSpanParam(ssize_t pointerIndex) {
    printSeparator();
    out << ".cellSpan(pointer: ";
    printParamOrReturn(pointerIndex);
    out << ")";
    // A reference return is printed after the parameters, and replaces this
    // with Ref, which is newer than Cell.
    refAvailabilityDecl = "Cell";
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

static clang::Module *getOwningModule(const clang::Decl *ClangDecl) {
  std::optional<clang::Module *> M;
  if (const auto *Instance = getTemplateInstantiationPattern(ClangDecl)) {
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
      : Owner(Owner) {}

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

    clang::QualType clangReturnTy = ClangDecl->getReturnType();
    bool returnIsStdSpan = isStdSpanType(clangReturnTy);
    ClangBoundsInfo returnBoundsInfo =
        ClangBoundsInfo::forReturn(clangReturnTy);
    bool returnHasBoundsInfo =
        returnIsStdSpan || returnBoundsInfo.hasBoundsAnnotation();
    bool returnValueIsNonEscapable = isNonEscapable(clangReturnTy);

    Type swiftReturnTy;
    if (const auto *funcDecl = dyn_cast<FuncDecl>(MappedDecl))
      swiftReturnTy = funcDecl->getResultInterfaceType();
    else if (const auto *ctorDecl = dyn_cast<ConstructorDecl>(MappedDecl))
      swiftReturnTy = ctorDecl->getResultInterfaceType();
    else
      ABORT("Unexpected AbstractFunctionDecl subclass.");

    // A C++ lvalue reference or a __single pointer imported as
    // Unsafe[Mutable]Pointer<T> can be wrapped in Ref<[Mutable]Cell<T>> if it
    // has lifetime info. A nullable pointer is wrapped in an Optional.
    // Functions returning a reference that are imported as initializers return
    // a copy, so only plain functions qualify.
    const auto *ClangFunc = dyn_cast<clang::FunctionDecl>(ClangDecl);
    bool returnIsReference = false;
    if (isa<FuncDecl>(MappedDecl) && (clangReturnTy->isLValueReferenceType() ||
                                      isSinglePointerType(clangReturnTy))) {
      if (!Self.SwiftContext.LangOpts.hasFeature(Feature::Cells))
        DLOG("Reference return value needs the Cells feature\n");
      else if (ConcretePointeeType(swiftReturnTy).isNull())
        DLOG("Reference return value not imported as a typed pointer\n");
      else if (isNonEscapable(clangReturnTy->getPointeeType()))
        DLOG("Reference to ~Escapable type cannot be stored in a Cell\n");
      else if (ClangFunc && ClangFunc->isOverloadedOperator())
        // The operator functions are hidden behind subscripts and operators.
        DLOG("Reference returned by an overloaded operator\n");
      else if (!printer.hasReferenceSupport())
        DLOG("_SwiftifyImport does not support references\n");
      else
        returnIsReference = true;
      // Clang rejects nullability on references, and API notes cannot add it.
      ASSERT(!returnIsReference || clangReturnTy->isPointerType() ||
             !swiftReturnTy->getOptionalObjectType());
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
        (returnIsStdSpan ||
         (returnBoundsInfo.CAT && !returnBoundsInfo.CAT->isCountInBytes()))) {
      clang::QualType elementTy;
      if (returnIsStdSpan)
        elementTy = getStdSpanElementType(clangReturnTy);
      else if (printer.canPrintCountedBy(returnBoundsInfo.CAT, swiftReturnTy))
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
    // The legacy mode keeps the [Mutable]Span<T> parameter signatures.
    const bool CellSpanParams =
        !LegacyLifetimebound &&
        Self.SwiftContext.LangOpts.hasFeature(Feature::Cells) &&
        Self.SwiftContext.LangOpts.hasFeature(
            Feature::SafeInteropCellSpanParameters) &&
        printer.hasCellSpanParamSupport();

    // Class instances are shared, so C++ could free the storage the return
    // value points into through an alias while the return value is alive.
    // SWIFT_STABLE_VIEW promises that this storage lives as long as the
    // foreign reference type instance does. C++ can still mutate the storage
    // through an alias, so the return value must also be wrapped in cells.
    const bool returnIsInCells = returnIsCellSpan || returnIsReference;
    const bool honorStableView =
        returnIsInCells && ClangFunc && getStableViewAttr(ClangFunc);
    auto isUnstableClassDependence = [&](const ParamDecl *fromParam,
                                         clang::QualType clangTy) {
      // A pointer to a class is imported as an optional.
      Type type =
          fromParam->getInterfaceType()->lookThroughSingleOptionalType();
      if (!type->isAnyClassReferenceType())
        return false;
      // This is the test that the warning for a redundant SWIFT_STABLE_VIEW
      // uses. It excludes e.g. a reference to a pointer, which the callee can
      // point elsewhere.
      return !honorStableView ||
             !clangTypeIsForeignReference(clangTy, Self.SwiftContext);
    };
    // The legacy mode does not express a dependence on a class, so the return
    // value keeps its unsafe type. If another dependence would make the return
    // value safe, the wrapper would omit the dependence on the class.
    bool skippedClassDependence = false;

    bool returnHasLifetimeInfo = false;
    if (getFirstImplicitObjectParamAnnotation<clang::LifetimeBoundAttr>(
            ClangDecl)) {
      DLOG("Found lifetimebound attribute on implicit 'this'\n");
      if (LifetimeboundSupported) {
        if (!isUnstableClassDependence(
                MappedDecl->getImplicitSelfDecl(/*createIfNeeded*/ true),
                cast<clang::CXXMethodDecl>(ClangDecl)->getThisType())) {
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
          skippedClassDependence = true;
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
      ClangBoundsInfo bounds = ClangBoundsInfo::forParam(clangParam);
      if (bounds.CAT && mappedIndex == SwiftifyInfoPrinter::SELF_PARAM_INDEX) {
        Self.diagnose(HeaderLoc(clangParam->getLocation()),
                      diag::warn_clang_ignored_bounds_on_self,
                      getAttributeName(bounds.CAT));
        auto swiftName = ClangDecl->template getAttr<clang::SwiftNameAttr>();
        ASSERT(swiftName &&
               "free function mapped to instance method without swift_name??");
        Self.diagnose(HeaderLoc(swiftName->getLocation()),
                 diag::note_swift_name_instance_method);
      } else if (bounds.CAT &&
                 // FIXME: abort instead of ignoring unsupported count attrs
                 printer.printCountedBy(
                     bounds.CAT, swiftParamTy, mappedIndex,
                     swiftParam->isImplicitlyUnwrappedOptional())) {
        DLOG("Found bounds info '" << clangParamTy << "'\n");
        attachMacro = paramHasBoundsInfo = true;
      }
      bool paramIsStdSpan =
          printer.registerStdSpanTypeMapping(swiftParamTy, clangParamTy);
      paramHasBoundsInfo |= paramIsStdSpan;

      bool paramHasLifetimeInfo = false;
      if (bounds.nonescaping) {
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
        if (!isUnstableClassDependence(swiftParam, clangParamTy)) {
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
          skippedClassDependence = true;
        }
      }
      if (UnaliasedInstantiationVisitor::checkTemplates(
              clangParamTy, paramHasLifetimeInfo, paramIsStdSpan)) {
        return false;
      }
      // C++ has no exclusivity, so C++ APIs are expected to handle aliased
      // arguments. Expose a noescape span parameter that is not the source of
      // a lifetime dependence (not lifetimebound) as Span<[Mutable]Cell<T>>,
      // which lets Swift pass aliased buffers. A restrict pointer rules out
      // aliasing, so it keeps the [inout Mutable]Span<T> signature.
      if (CellSpanParams && bounds.nonescaping &&
          !clangParam->template hasAttr<clang::LifetimeBoundAttr>() &&
          mappedIndex != SwiftifyInfoPrinter::SELF_PARAM_INDEX &&
          (paramIsStdSpan || (bounds.CAT && paramHasBoundsInfo &&
                              !bounds.CAT->isCountInBytes()))) {
        clang::QualType elementTy = paramIsStdSpan
                                        ? getStdSpanElementType(clangParamTy)
                                        : clangParamTy->getPointeeType();
        if (clangParamTy.isRestrictQualified())
          DLOG("restrict parameter rules out aliasing, keeping [Mutable]Span\n");
        else if (elementTy.isNull())
          DLOG("Span parameter cannot be wrapped in cells\n");
        else if (isNonEscapable(elementTy))
          DLOG("~Escapable elements cannot be stored in a Cell\n");
        else
          printer.printCellSpanParam(mappedIndex);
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

    if (skippedClassDependence && returnHasLifetimeInfo) {
      DLOG("Return value with lifetime info also depends on a class\n");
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
    if (returnBoundsInfo.CAT &&
        printer.printCountedBy(returnBoundsInfo.CAT, swiftReturnTy,
                               SwiftifyInfoPrinter::RETURN_VALUE_INDEX,
                               MappedDecl->isImplicitlyUnwrappedOptional())) {
      DLOG("Found bounds info '" << clang::QualType(returnBoundsInfo.CAT, 0)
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

namespace {
using namespace swift;

struct SafeFFImplParamInfo : ClangBoundsInfo {
  /// Referenced purely as another parameter's bound, so dropped from the
  /// forwarding call.
  bool isElidedBoundsParam = false;
  /// The span has cells for elements.
  bool hasCellElements = false;
  /// The element type of a `std::span` that does not escape, which carries
  /// its own bounds, and whether its elements can be written to.
  Type stdSpanElement = Type();
  bool isStdSpanMutable = false;

  bool isStdSpan() const { return !stdSpanElement.isNull(); }
  /// Whether the parameter is a span or a buffer pointer in the safe
  /// signature.
  bool isTransformed() const { return hasBoundsAnnotation() || isStdSpan(); }
};

/// The classification of a (possibly optional) pointer type.
struct PointerClassification {
  Type pointee;   // Element type for typed pointers; null for raw/non-pointer.
  bool isMutable; // True for `UnsafeMutable*Pointer` families.
};

/// Peel an optional (`?`/`!`) pointer type and classify the underlying pointer.
PointerClassification classifyPointerType(Type ty) {
  if (Type object = ty->getOptionalObjectType())
    ty = object;
  PointerTypeKind ptk;
  Type pointee = ty->getAnyPointerElementType(ptk);
  if (!pointee)
    return {Type(), /*isMutable=*/false};
  bool isMutable = false;
  switch (ptk) {
  case PTK_UnsafeMutablePointer:
  case PTK_AutoreleasingUnsafeMutablePointer:
  case PTK_UnsafeMutableRawPointer:
    isMutable = true;
    break;
  case PTK_UnsafePointer:
  case PTK_UnsafeRawPointer:
    isMutable = false;
    break;
  }
  // Raw pointers report the empty tuple as their "element"; treat that as
  // having no pointee for the purposes of `Span<Pointee>()`.
  if (pointee->isVoid())
    return {Type(), isMutable};
  return {pointee, isMutable};
}

/// The buffer/span type a transformed pointer parameter has in the expected
/// declaration, and the information necessary to construct one.
struct SafeBufferSpelling {
  StringRef name;       // "Span", "UnsafeBufferPointer", ...
  StringRef initLabel;  // "start" or "_unsafeStart".
  StringRef countLabel; // "count" or "byteCount".
  Type pointee;         // empty if RawSpan/RawBufferPointer
  /// The pointer is an `OpaquePointer`, which the raw buffer initializers do
  /// not accept directly; it has to be converted to an `UnsafeRawPointer`.
  bool castToRawPointer = false;
  /// "MutableCell" or "Cell" if the elements are cells of `pointee`, to which
  /// the pointer has to be rebound.
  StringRef cellName = {};

  /// Select the type for a parameter based on its bounds flags and mutability.
  static SafeBufferSpelling forParam(const SafeFFImplParamInfo &info,
                                     Type pty) {
    // A `std::span` is rebound from its `data()`.
    if (info.isStdSpan())
      return {"Span",
              "_unsafeStart",
              "count",
              info.stdSpanElement,
              /*castToRawPointer=*/false,
              info.isStdSpanMutable ? "MutableCell" : "Cell"};
    ASSERT(info.CAT && "neither a counted pointer nor a std::span");
    auto [pointee, isMutable] = classifyPointerType(pty);
    bool span = info.nonescaping;
    bool raw = info.CAT->isCountInBytes();

    // Each (span, raw) combination maps to a distinct type family; within a
    // family, mutability picks the concrete spelling. A span of cells is a
    // `Span` either way, and mutability picks the cell.
    StringRef name;
    if (span && raw)
      name = isMutable ? "MutableRawSpan" : "RawSpan";
    else if (span)
      name = isMutable && !info.hasCellElements ? "MutableSpan" : "Span";
    else if (raw)
      name = isMutable ? "UnsafeMutableRawBufferPointer"
                       : "UnsafeRawBufferPointer";
    else
      name = isMutable ? "UnsafeMutableBufferPointer" : "UnsafeBufferPointer";

    StringRef initLabel = span ? "_unsafeStart" : "start";
    // Only a RawSpan deals in absolute bytes.
    StringRef countLabel = (span && raw) ? "byteCount" : "count";

    Type unwrapped = pty;
    if (Type object = unwrapped->getOptionalObjectType())
      unwrapped = object;
    bool isOpaque = raw && unwrapped->getAnyNominal() ==
                               pty->getASTContext().getOpaquePointerDecl();
    StringRef cellName;
    if (info.hasCellElements)
      cellName = isMutable ? "MutableCell" : "Cell";
    return {name,     initLabel, countLabel, raw ? Type() : pointee,
            isOpaque, cellName};
  }

  /// Emit the initializer expression producing the safe value from a pointer
  /// and an already-`Int`-typed count expression, e.g.
  /// `unsafe Span(_unsafeStart: x, count: _count0)`.
  void printInitializer(llvm::raw_ostream &os, const llvm::Twine &ptrExpr,
                        const llvm::Twine &countExpr) const {
    os << "unsafe " << name << "(" << initLabel << ": ";
    // `UnsafeRawPointer.init?(_: OpaquePointer?)` preserves optionality.
    if (castToRawPointer) {
      os << "UnsafeRawPointer(" << ptrExpr << ")";
    } else if (!cellName.empty()) {
      // A cell has the layout of its value.
      os << "UnsafeRawPointer(" << ptrExpr << ").assumingMemoryBound(to: ";
      printElementTypeName(os);
      os << ".self)";
    } else {
      os << ptrExpr;
    }
    os << ", " << countLabel << ": " << countExpr << ")";
  }

  void printElementTypeName(llvm::raw_ostream &os) const {
    // The module selector keeps a C or C++ type named `Cell` out of the way.
    if (!cellName.empty())
      os << "Swift::" << cellName << "<" << pointee << ">";
    else
      os << pointee;
  }

  void printTypeName(llvm::raw_ostream &os) const {
    os << name;
    if (pointee) {
      os << "<";
      printElementTypeName(os);
      os << ">";
    }
  }

  /// The type printTypeName spells, or a null type if the standard library
  /// lacks it.
  Type getType(ASTContext &ctx) const {
    auto *nominal =
        dyn_cast_or_null<NominalTypeDecl>(getKnownSingleDecl(ctx, name));
    if (!nominal)
      return Type();
    if (!pointee)
      return nominal->getDeclaredInterfaceType();
    Type element = pointee;
    if (!cellName.empty()) {
      auto *cell =
          dyn_cast_or_null<NominalTypeDecl>(getKnownSingleDecl(ctx, cellName));
      if (!cell)
        return Type();
      element = NominalType::get(cell, Type(), {pointee}, ctx);
    }
    return NominalType::get(nominal, Type(), {element}, ctx);
  }

  /// Whether the type is `MutableSpan` or `MutableRawSpan`, which a parameter
  /// takes `inout`.
  bool isMutableSpan() const {
    return name == "MutableSpan" || name == "MutableRawSpan";
  }
};

/// One argument of the forwarding call the generated peer makes to the safe
/// original: its argument label, the Swift source spelling to pass, whether it
/// is passed `inout`, and whether its type is unsafe (so the call needs
/// `unsafe`).
struct CallArg {
  Identifier label;
  std::string name;
  bool isInout;
  /// The forwarded value has an unsafe type (a pointer / buffer pointer), so
  /// the forwarding call must be marked `unsafe`.
  bool isUnsafe;

  CallArg(Identifier label, std::string name, bool isInout,
          bool isUnsafe = false)
      : label(label), name(std::move(name)), isInout(isInout),
        isUnsafe(isUnsafe) {}
};

llvm::raw_ostream &operator<<(llvm::raw_ostream &os, const CallArg &arg) {
  if (!arg.label.empty())
    os << arg.label.str() << ": ";
  if (arg.isInout)
    os << "&";
  os << arg.name;
  return os;
}

/// Emit a pre-call `let`/`var` binding that constructs the bufferpointer/span
/// for a single annotated unsafe pointer parameter, returning the name of the
/// local variable to pass at the call site.
std::string emitSafeValueBinding(ClangImporter::Implementation &Impl,
                                 const AbstractFunctionDecl *importedAFD,
                                 const SafeFFImplParamInfo &info,
                                 const ParamDecl *targetParam, Type safeType,
                                 std::string bindingName, std::string countName,
                                 std::string dataName, bool isInout,
                                 llvm::raw_ostream &os) {
  DLOG_SCOPE("Binding safe buffer\n");
  std::string pointerName = escapeSwiftIdentifier(targetParam->getName());
  Type pty = targetParam->getInterfaceType();
  StringRef bindKeyword = isInout ? "var" : "let";

  SafeBufferSpelling typeInfo = SafeBufferSpelling::forParam(info, pty);

  // A `std::span` holds its pointer and its count. An empty one may have no
  // pointer, which gives an empty span.
  if (info.isStdSpan()) {
    os << "    let " << countName << " = Int(" << pointerName << ".size())\n";
    os << "    let " << bindingName << " = if let " << dataName << " = unsafe "
       << pointerName << ".data() { ";
    typeInfo.printInitializer(os, dataName, countName);
    os << " } else { ";
    // A cell of a pointer, for one, is itself unsafe.
    if (info.stdSpanElement->isUnsafe())
      os << "unsafe ";
    typeInfo.printTypeName(os);
    os << "() }\n";
    return bindingName;
  }
  ASSERT(info.CAT && "neither a counted pointer nor a std::span");

  bool isOptionalPointer = !pty->getOptionalObjectType().isNull();

  // The count comes straight from the C caller. Bind it as an `Int` and
  // validate it (`>= 0`) before constructing any buffer: an UnsafeBufferPointer
  // with a negative count is UB.
  //
  // For a `_or_null` pointer, however, a null pointer carries no buffer and its
  // count is not meaningful (the C contract permits it to be negative). Clamp
  // the count to 0 in that case so the null branch constructs an empty
  // collection and the precondition only constrains the non-null case.
  os << "    let " << countName << " = ";
  if (info.CAT->isOrNull() && isOptionalPointer) {
    os << "(";
    if (pty->isUnsafe())
      os << "unsafe ";
    os << pointerName << " != nil) ? Int(";
    info.emitBoundsExpr(Impl, importedAFD, os);
    os << ") : 0\n";
    os << "    precondition(" << countName
       << " >= 0, \"non-null buffer with negative count\")\n";
  } else {
    os << "Int(";
    info.emitBoundsExpr(Impl, importedAFD, os);
    os << ")\n";
    os << "    precondition(" << countName
       << " >= 0, \"buffer with negative count\")\n";
    if (isOptionalPointer)
      os << "    precondition(unsafe " << pointerName << " != nil || "
         << countName << " == 0, \"null buffer with non-zero count\")\n";
  }
  StringRef countExpr = countName;

  bool safeTypeIsOptional =
      safeType && !safeType->getOptionalObjectType().isNull();
  bool generateSpan = info.nonescaping;

  // Bind argument to a local variable even when not strictly necessary.
  // This simplifies generating the forwarding call.
  os << "    " << bindKeyword << " " << bindingName;
  if (isOptionalPointer && safeTypeIsOptional) {
    // Nullable pointer, Optional safe value: a null pointer maps to `nil`.
    if (generateSpan) {
      os << ": ";
      typeInfo.printTypeName(os);
      os << "? = if unsafe " << pointerName << " != nil { ";
      typeInfo.printInitializer(os, pointerName + "!", countExpr);
      os << " } else { nil }\n";
    } else {
      os << " = unsafe " << pointerName << ".map { ";
      typeInfo.printInitializer(os, "$0", countExpr);
      os << " }\n";
    }
  } else if (isOptionalPointer && generateSpan) {
    // Nullable pointer, non-Optional Span: a null pointer maps to an empty
    // span.
    os << " = if unsafe " << pointerName << " != nil { ";
    typeInfo.printInitializer(os, pointerName + "!", countExpr);
    os << " } else { ";
    typeInfo.printTypeName(os);
    os << "() }\n";
  } else {
    // The remaining cases need no nil-guard: either the pointer is
    // non-nullable, or it is a nullable buffer pointer whose own initializer
    // accepts a null base (mapping null to an empty buffer).
    os << " = ";
    typeInfo.printInitializer(os, pointerName, countExpr);
    os << "\n";
  }

  return bindingName;
}

/// Derive per-parameter bounds/nonescaping info by walking \p clangFD, which
/// is imported as \p importedAFD, into \p infos, and flag the parameters
/// referenced purely as another parameter's count (which are dropped from the
/// forwarding call). \p infos is indexed by clang parameter position
/// (`clangFD->getNumParams()` entries). Returns false if there is no safe
/// signature. The rules are the same for a C and for a C++ function.
bool deriveParamInfo(ClangImporter::Implementation &Impl,
                     const AbstractFunctionDecl *importedAFD,
                     const clang::FunctionDecl *clangFD,
                     llvm::SmallVectorImpl<SafeFFImplParamInfo> &infos) {
  DLOG_SCOPE("Deriving parameter info\n");
  assert(infos.empty());
  ASSERT(importedAFD->getParameters()->size() == clangFD->getNumParams() &&
         "imported and clang parameter lists should agree");
  // The generated entry point is Swift source, which cannot name an unaliased
  // template instantiation.
  auto hasUnaliasedTemplate = [](clang::QualType type) {
    return UnaliasedInstantiationVisitor::checkTemplates(
        type, /*hasLifetime=*/false, /*isStdSpan=*/false);
  };
  // FIXME: Support operators.
  if (clangFD->isOverloadedOperator() ||
      hasUnaliasedTemplate(clangFD->getReturnType())) {
    DLOG("Operator or unaliased template result\n");
    return false;
  }
  // A safe result isn't supported yet (#95186). Reject a `__counted_by` or
  // `__sized_by` result.
  clang::QualType resultType = clangFD->getReturnType();
  if (resultType->getAs<clang::CountAttributedType>()) {
    DLOG("Annotated result\n");
    return false;
  }
  // Swift currently doesn't allow `~Escapable` types to be returned by default
  // (unless the `Lifetimes` feature is enabled). If the imported return type is
  // `~Escapable`, then neither the imported C function nor a safe
  // `@c @implementation` of it can be declared, so just bail.
  //
  // TODO: Relax this when Lifetimes is enabled and when the C function / safe
  // implementation can express the required lifetime.
  if (importer::isNonEscapable(Impl.SwiftContext.evaluator,
                               resultType.getTypePtr(), &Impl)) {
    DLOG("~Escapable result\n");
    return false;
  }
  SwiftCountExprEmitter SCEE(Impl, importedAFD);
  for (const clang::ParmVarDecl *clangParam : clangFD->parameters()) {
    clang::QualType paramType = clangParam->getType();
    if (hasUnaliasedTemplate(paramType)) {
      DLOG("Unaliased template parameter\n");
      return false;
    }
    SafeFFImplParamInfo info{ClangBoundsInfo::forParam(clangParam)};
    // A `std::span` that does not escape is a span of cells too.
    if (info.nonescaping && isStdSpanType(paramType)) {
      clang::QualType element =
          getStdSpanElementTypeAsWritten(clangFD->getASTContext(), paramType);
      // The generated source names the element type.
      if (element.isNull() || hasUnaliasedTemplate(element)) {
        DLOG("std::span element that cannot be named\n");
        return false;
      }
      // As for a counted pointer, the element is what the imported pointer
      // points to. A pointer to a foreign reference type is imported as an
      // object, which has no such element.
      Type pointerType = Impl.importTypeIgnoreIUO(
          clangFD->getASTContext().getPointerType(element),
          ImportTypeKind::Value, [](Diagnostic &&) {},
          /*allowNSUIntegerAsInt=*/false, Bridgeability::None,
          ImportTypeAttrs());
      if (pointerType)
        info.stdSpanElement = ConcretePointeeType(pointerType);
      if (!info.stdSpanElement) {
        DLOG("std::span element without an imported pointer\n");
        return false;
      }
      info.isStdSpanMutable = !element.isConstQualified();
      info.hasCellElements = true;
    }
    if (!info.CAT) {
      infos.push_back(info);
      continue;
    }

    // _SwiftifyImport keeps a pointer it can't transform with its imported
    // type. Don't replicate that here.
    // Supporting a partially safe `@c @implementation` interface that could be
    // made safe in the future doesn't make sense. If we allowed them now it
    // would result in a source break for adopters of SafeFFImpl when we add
    // support for more kinds of counted_by-like parameters in the future.
    Type importedParamTy = getImportedParamType(importedAFD, clangParam);
    if (!isSupportedCountedByPointer(clangFD->getASTContext(), info.CAT,
                                     importedParamTy)) {
      DLOG("Not a supported counted_by-like annotation\n");
      return false;
    }
    if (!SCEE.computeSwiftCountExpr(info.CAT->getCountExpr())) {
      DLOG("Count expression cannot be represented in Swift\n");
      return false;
    }

    // A C or C++ caller may alias a pointer that is not `restrict`, which
    // `[Mutable]Span` rules out, so its span has cells for elements.
    if (info.nonescaping && !paramType.isRestrictQualified()) {
      // FIXME: Support a byte count, for which there is no span of cells.
      if (info.CAT->isCountInBytes()) {
        DLOG("Byte count that may be aliased\n");
        return false;
      }
      info.hasCellElements = true;
    }

    infos.push_back(info);
  }

  // A bound may refer to a later parameter, so the elided parameters can only
  // be flagged once every entry exists.
  for (const SafeFFImplParamInfo &info : infos)
    if (std::optional<unsigned> idx = info.getReferencedParamIndex()) {
      // FIXME: Support a count that is passed by reference.
      if (clangFD->getParamDecl(*idx)->getType()->isReferenceType()) {
        DLOG("Count passed by reference\n");
        return false;
      }
      infos[*idx].isElidedBoundsParam = true;
    }

  // Without a `__counted_by` or `__sized_by` parameter, nothing is made safe,
  // so there's no safe signature: such a C function is implemented with an
  // unsafe `@c @implementation`.
  return llvm::any_of(infos, [](const SafeFFImplParamInfo &info) {
    return info.isTransformed();
  });
}

/// Synthesizes the declaration that a safe `@c @implementation` of
/// \p importedAFD must match, or a safe `@cxx @implementation` if \p isCxx.
/// Returns null if there's no safe signature.
///
/// Currently the parameters of the returned `FuncDecl` are those of the
/// `importedAFD` except:
///
/// * Appropriately annotated pointer types are replaced with safer types
/// * Count parameters used by __counted_by like types might be removed.
FuncDecl *
synthesizeExpectedSafeFFImplDecl(ClangImporter::Implementation &Impl,
                                 const AbstractFunctionDecl *importedAFD,
                                 bool isCxx) {
  // A virtual method of a foreign reference type is imported as a thunk. The
  // method the thunk calls has the C++ declaration.
  if (const auto *thunk = dyn_cast<FuncDecl>(importedAFD))
    if (const auto *method = Impl.getOriginalForVirtualThunk(thunk))
      importedAFD = method;
  const auto *importedFD = dyn_cast<FuncDecl>(importedAFD);
  const auto *clangFD =
      dyn_cast_or_null<clang::FunctionDecl>(importedAFD->getClangDecl());
  if (!importedFD || !clangFD)
    return nullptr;
  llvm::SmallVector<SafeFFImplParamInfo, 16> infos;
  if (!deriveParamInfo(Impl, importedFD, clangFD, infos))
    return nullptr;

  ASTContext &ctx = Impl.SwiftContext;
  DeclContext *dc = importedFD->getDeclContext();
  llvm::SmallVector<ParamDecl *, 8> params;
  llvm::SmallVector<Identifier, 8> labels;
  for (auto [info, importedParam, clangParam] : llvm::zip_equal(
           infos, *importedFD->getParameters(), clangFD->parameters())) {
    if (info.isElidedBoundsParam)
      continue;
    Type type = importedParam->getInterfaceType();
    // A C++ reference is spelled as in any `@cxx` implementation, `inout` or,
    // if it is const, `borrowing`.
    auto specifier = ParamSpecifier::Default;
    clang::QualType clangType = clangParam->getType();
    if (importedParam->isInOut())
      specifier = ParamSpecifier::InOut;
    else if (clangType->isLValueReferenceType() &&
             clangType->getPointeeType().isConstQualified())
      specifier = ParamSpecifier::Borrowing;
    bool isIUO = importedParam->isImplicitlyUnwrappedOptional();
    if (info.isTransformed()) {
      SafeBufferSpelling spelling = SafeBufferSpelling::forParam(info, type);
      Type safeType = spelling.getType(ctx);
      if (!safeType)
        return nullptr;
      // Only an `_or_null` pointer keeps its optionality, unless it is
      // implicitly unwrapped.
      if (info.CAT && info.CAT->isOrNull() && type->getOptionalObjectType() &&
          !isIUO)
        safeType = OptionalType::get(safeType);
      type = safeType;
      isIUO = false;
      if (spelling.isMutableSpan())
        specifier = ParamSpecifier::InOut;
    }
    // The parameter has the Clang node of the parameter it stands for.
    auto *param = Impl.createDeclWithClangNode<ParamDecl>(
        clangParam, AccessLevel::Private, SourceLoc(), SourceLoc(),
        importedParam->getArgumentName(), SourceLoc(),
        importedParam->getParameterName(), dc);
    param->setImplicit();
    param->setSpecifier(specifier);
    param->setInterfaceType(type);
    param->setImplicitlyUnwrappedOptional(isIUO);
    params.push_back(param);
    labels.push_back(importedParam->getArgumentName());
  }

  // A member of a C++ namespace, or a static method.
  auto staticSpelling = importedFD->isStatic()
                            ? StaticSpellingKind::KeywordStatic
                            : StaticSpellingKind::None;
  auto *decl = FuncDecl::createImplicit(
      ctx, staticSpelling, DeclName(ctx, importedFD->getBaseName(), labels),
      SourceLoc(),
      /*Async=*/false, /*Throws=*/false, /*ThrownType=*/Type(),
      /*GenericParams=*/nullptr, ParameterList::create(ctx, params),
      importedFD->getResultInterfaceType(), dc);
  decl->setImplicitlyUnwrappedOptional(
      importedFD->isImplicitlyUnwrappedOptional());
  // A method that is not const.
  if (importedFD->isMutating())
    decl->setSelfAccessKind(SelfAccessKind::Mutating);
  // Explicit, like the attributes the user writes, so that a diagnostic that
  // prints the declaration shows them.
  if (isCxx)
    decl->getAttrs().add(new (ctx) CxxDeclAttr(/*Name=*/"",
                                               /*Implicit=*/false));
  else
    decl->getAttrs().add(new (ctx) CDeclAttr(/*Name=*/"", /*Implicit=*/false,
                                             /*Underscored=*/false));
  decl->getAttrs().add(new (ctx) ObjCImplementationAttr(
      Identifier(), SourceLoc(), SourceRange()));
  return decl;
}

/// Emit the generated peer's `@c @implementation func NAME(PARAMS) -> RET {`
/// header, inheriting access from the safe original \p safeDecl and taking the
/// signature \p targetParams of the imported C entry point. The peer of a
/// `@cxx` safe original is a `@cxx @implementation`, which spells a C++
/// reference of \p clangFD as `inout` or `borrowing`.
void emitPeerSignature(llvm::raw_ostream &os,
                       const AbstractFunctionDecl *safeDecl,
                       const AbstractFunctionDecl *importedAFD,
                       const clang::FunctionDecl *clangFD,
                       const ParameterList *targetParams, Type resultTy,
                       Identifier name) {
  DLOG_SCOPE("Emitting peer signature\n");
  if (safeDecl->getAttrs().hasAttribute<CxxDeclAttr>()) {
    if (safeDecl->getExplicitSafety() == ExplicitSafety::Unsafe)
      os << "@unsafe ";
    // The C++ name is spelled out, as the safe original may be renamed.
    os << "@cxx(";
    printIdentifierEscapingIfNeeded(safeDecl->getCDeclName(), os);
    os << ") @implementation\n";
  } else {
    os << "@c @implementation\n";
  }
  // The access level an extension gives its members needs no modifier, which
  // would be redundant there.
  AccessLevel access = safeDecl->getFormalAccess();
  auto *ext = dyn_cast<ExtensionDecl>(safeDecl->getDeclContext());
  if (!ext || ext->getDefaultAccessLevel() != access)
    if (StringRef spelling = getAccessLevelSpelling(access); !spelling.empty())
      os << spelling << " ";
  // A member of a C++ namespace, or a static method.
  if (importedAFD->isStatic())
    os << "static ";
  // A method that is not const, unless its `self` is a `Ref` of a cell.
  if (const auto *safeFD = dyn_cast<FuncDecl>(safeDecl);
      safeFD && safeFD->isMutating())
    os << "mutating ";
  // A method that overrides a method of a Swift superclass.
  auto *loader = safeDecl->getASTContext().getClangModuleLoader();
  if (loader->getOverriddenSuperclassMember(importedAFD))
    os << "override ";
  os << "func ";
  printSwiftIdentifier(name, os);
  os << "(";
  unsigned index = 0;
  llvm::interleaveComma(*targetParams, os, [&](auto *param) {
    os << "_ ";
    printSwiftIdentifier(param->getName(), os,
                         PrintNameContext::FunctionParameterLocal);
    os << ": ";
    clang::QualType clangType = clangFD->getParamDecl(index++)->getType();
    if (param->isInOut())
      os << "inout ";
    else if (clangType->isLValueReferenceType() &&
             clangType->getPointeeType().isConstQualified())
      os << "borrowing ";
    os << param->getInterfaceType();
  });
  os << ")";
  if (resultTy)
    os << " -> " << resultTy;
  os << " {\n";
}

/// Emit the pre-call bindings that reconstruct each safe value (Span,
/// UnsafeBufferPointer, ...) from the unsafe pointer/count pair, collecting the
/// arguments to forward into \p callArgs. Returns false if the safe
/// original's parameters cannot be reconciled with the imported unsafe
/// signature for some reason (this shouldn't happen).
bool emitArgumentBindings(llvm::raw_ostream &os,
                          ClangImporter::Implementation &Impl,
                          const AbstractFunctionDecl *importedAFD,
                          const ParameterList *targetParams,
                          const ParameterList *sourceParams,
                          ArrayRef<SafeFFImplParamInfo> infos,
                          llvm::SmallVectorImpl<CallArg> &callArgs) {
  DLOG_SCOPE("Emitting argument bindings\n");
  llvm::StringSet<> reservedNames;
  for (auto *param : *targetParams)
    reservedNames.insert(param->getName().str());
  auto uniqueLocalName = [&](const llvm::Twine &base) -> std::string {
    std::string candidate = base.str();
    // It's quite unlikely that we clash with one of the human written parameter
    // names, so just appending '_' until we no longer clash should be fine.
    while (!reservedNames.insert(candidate).second)
      candidate += "_";
    return candidate;
  };
  auto assertExpr = [](bool pred) -> bool {
    assert(pred && "mismatching signature");
    return pred;
  };

  // Dense index for the locals we actually emit. It advances only when a
  // binding is written. N.B: the generated `_safeArgN`/`_countN` names have no
  // gaps (plainly-forwarded parameters bind no local).
  unsigned localIdx = 0;
  unsigned callArgIdx = 0;
  // Walk the unsafe parameters in order (skipping elided count parameters),
  // construct the appropriate safe(r) buffer type for each annotated pointer
  // parameter, and collect the variable name to forward.
  for (auto [index, param] : llvm::enumerate(*targetParams)) {
    DLOG_SCOPE("Emitting '" << param->getParameterName() << "'\n");
    const SafeFFImplParamInfo &info = infos[index];
    if (info.isElidedBoundsParam)
      continue;
    if (!assertExpr(callArgIdx < sourceParams->size()))
      return false;
    const ParamDecl *sourceParam = sourceParams->get(callArgIdx);
    bool isInout = sourceParam->isInOut();
    Identifier label = sourceParam->getArgumentName();
    if (info.isTransformed()) {
      Type srcType = sourceParam->getInterfaceType();
      std::string dataName;
      if (info.isStdSpan())
        dataName = uniqueLocalName("_data" + llvm::Twine(localIdx));
      callArgs.emplace_back(
          label,
          emitSafeValueBinding(
              Impl, importedAFD, info, param, srcType,
              uniqueLocalName("_safeArg" + llvm::Twine(localIdx)),
              uniqueLocalName("_count" + llvm::Twine(localIdx)), dataName,
              isInout, os),
          isInout, /*isUnsafe=*/!info.nonescaping || srcType->isUnsafe());
      ++localIdx;
    } else {
      // A C++ reference that is not const is forwarded 'inout'. Plain C params
      // are never 'inout'.
      if (!assertExpr(isInout == param->isInOut()))
        return false;
      callArgs.emplace_back(label, escapeSwiftIdentifier(param->getName()),
                            isInout, param->getInterfaceType()->isUnsafe());
    }
    ++callArgIdx;
  }

  return assertExpr(sourceParams->size() == callArgs.size());
}

void emitForwardingCall(llvm::raw_ostream &os, ArrayRef<CallArg> callArgs,
                        const AbstractFunctionDecl *safeDecl, Type resultTy) {
  bool forwardsUnsafe =
      safeDecl->getExplicitSafety() == ExplicitSafety::Unsafe ||
      (resultTy && resultTy->isUnsafe()) ||
      llvm::any_of(callArgs, [](const CallArg &arg) { return arg.isUnsafe; });
  os << "    " << (resultTy ? "return " : "")
     << (forwardsUnsafe ? "unsafe " : "");
  // Only this peer can name the safe original of a virtual method, which
  // unqualified lookup does not take into account.
  if (safeDecl->isSafeFFImplOfVirtualMethod())
    os << "self.";
  // The C entry point calls the safe original, so call it by its own name. For
  // `@c`, that's also the imported function's base name.
  printSwiftIdentifier(safeDecl->getBaseIdentifier(), os);
  os << "(";
  llvm::interleaveComma(callArgs, os);
  os << ")\n}";
}

/// The compiler-internal implementation of the `_AddSafeFFImplPeer` macro.
/// Given an `@c @implementation` Swift function, it synthesizes a C-callable
/// (`@c @implementation`) peer with the unsafe signature of the imported C
/// entry point, forwarding to the safe original by constructing safe(r) values
/// (Span, UnsafeBufferPointer, ...) from each unsafe pointer/count pair.
class SafeFFImplMacro : public InternalMacro {
  /// Needed to look up the imported types of the declarations referenced by
  /// count expressions.
  ClangImporter::Implementation &Impl;

public:
  explicit SafeFFImplMacro(ClangImporter::Implementation &Impl) : Impl(Impl) {}
  std::string expandAttached(ASTContext &ctx, Decl *attachedTo) const override;
};

#ifndef NDEBUG
static StringRef tryGetName(const Decl *D, SmallVectorImpl<char> &scratch) {
  if (!D)
    return "<null>";
  if (const auto *VD = dyn_cast<ValueDecl>(D)) {
    DeclName Name = VD->getName();
    if (Name.isSpecial())
      return "<special-name>";
    return VD->getName().getString(scratch);
  }
  return "<not-a-named-decl>";
}
#endif

std::string SafeFFImplMacro::expandAttached(ASTContext &ctx,
                                            Decl *attachedTo) const {
#ifndef NDEBUG
  SmallVector<char, 0> scratch;
#endif
  DLOG_SCOPE("Expanding @" << InternalMacroName::AddSafeFFImplPeer << " for "
                           << tryGetName(attachedTo, scratch) << "\n");
  // Every bail-out below means we committed to synthesizing a C entry point
  // (attachSafeFFImplPeerMacroIfNeeded attached this macro) but then could not.
  // Returning an empty expansion would silently drop the C symbol and surface
  // only as a link error, so each failure should emit some error message.
  auto cannotLower = [&](Decl *at) -> std::string {
    if (auto *vd = dyn_cast_or_null<ValueDecl>(at))
      ctx.Diags.diagnose(vd->getLoc(), diag::implementation_safe_cannot_lower,
                         vd, vd->getAttrs().hasAttribute<CxxDeclAttr>());
    return "";
  };

  auto *safeDecl = dyn_cast<AbstractFunctionDecl>(attachedTo);
  if (!safeDecl) {
    DLOG("Safe decl is not a function\n");
    return cannotLower(attachedTo);
  }

  // SafeFFImpl's C entry point has the signature of the imported C function
  // that the safe `@c @implementation` implements.
  auto *importedAFD = dyn_cast_or_null<AbstractFunctionDecl>(
      safeDecl->getImplementedObjCDecl());
  if (!importedAFD) {
    DLOG("Cannot find original C function\n");
    return cannotLower(safeDecl);
  }
  // A virtual method of a foreign reference type is imported as a thunk,
  // which has its Swift name. The peer implements the method the thunk calls.
  Identifier peerName = importedAFD->getBaseIdentifier();
  if (auto *thunk = dyn_cast<FuncDecl>(importedAFD))
    if (auto *method = Impl.getOriginalForVirtualThunk(thunk))
      importedAFD = method;
  const auto *clangFD =
      dyn_cast_or_null<clang::FunctionDecl>(importedAFD->getClangDecl());
  if (!clangFD) {
    DLOG("Cannot find clang decl\n");
    return cannotLower(safeDecl);
  }

  auto *importedFD = dyn_cast<FuncDecl>(importedAFD);
  if (!importedFD) {
    DLOG("Imported decl is not a normal function\n");
    return cannotLower(safeDecl);
  }

  auto *targetParams = importedAFD->getParameters();
  auto *sourceParams = safeDecl->getParameters();

  // The forwarding loop below indexes `infos` (clang parameter domain) by the
  // imported Swift parameter position. The signatures always align for a C or
  // C++ function, but a `swift_name`/`swift_error` remapping could make them
  // diverge in the future when ObjC support is added.
  if (targetParams->size() != clangFD->getNumParams()) {
    DLOG("Mismatching parameter lists between Swift and clang decls\n");
    return cannotLower(safeDecl);
  }

  // The peer refers to every parameter by name.
  if (llvm::any_of(*targetParams, [](const ParamDecl *param) {
        return param->getName().empty();
      })) {
    DLOG("Unnamed parameter\n");
    return cannotLower(safeDecl);
  }

  llvm::SmallVector<SafeFFImplParamInfo, 16> infos;
  if (!deriveParamInfo(Impl, importedAFD, clangFD, infos))
    return cannotLower(safeDecl);

  Type resultTy = importedFD->getResultInterfaceType();
  if (resultTy && resultTy->isVoid())
    resultTy = Type();

  // Emit directly into the final buffer, in source order.
  std::string result;
  llvm::raw_string_ostream os(result);
  emitPeerSignature(os, safeDecl, importedAFD, clangFD, targetParams, resultTy,
                    peerName);
  llvm::SmallVector<CallArg, 16> callArgs;
  if (!emitArgumentBindings(os, Impl, importedAFD, targetParams, sourceParams,
                            infos, callArgs)) {
    DLOG("Could not bind arguments\n");
    return cannotLower(safeDecl);
  }
  emitForwardingCall(os, callArgs, safeDecl, resultTy);
  return result;
}

} // namespace

FuncDecl *
ExpectedSafeFFImplDeclRequest::evaluate(Evaluator &evaluator,
                                        const AbstractFunctionDecl *imported,
                                        bool isCxx) const {
  auto *importer = static_cast<ClangImporter *>(
      imported->getASTContext().getClangModuleLoader());
  return synthesizeExpectedSafeFFImplDecl(importer->Impl, imported, isCxx);
}

MacroDecl *ClangImporter::Implementation::createSafeFFImplMacroDecl(
    DeclName introducedName) {
  ASTContext &ctx = SwiftContext;
  DeclContext *dc = ctx.getStdlibModule();
  if (!dc)
    dc = ctx.MainModule;

  auto *macro = new (ctx) MacroDecl(
      /*macroLoc=*/SourceLoc(),
      DeclName(ctx.getIdentifier(InternalMacroName::AddSafeFFImplPeer)),
      /*nameLoc=*/SourceLoc(), /*genericParams=*/nullptr,
      /*parameterList=*/nullptr, /*arrowLoc=*/SourceLoc(),
      /*resultType=*/nullptr, /*definition=*/nullptr, dc);
  macro->setImplicit();

  // `@attached(peer, names: named(<introducedName>))`: the peer is an unsafe
  // overload of the safe original whose compound name matches the C interface
  // (e.g. `foo(_:_:)` taking pointer and count), which may differ in arity from
  // the safe original (e.g. `foo(_:)` taking a Span).
  // This is important because @implementation processing does a compound name
  // lookup, which won't trigger expansion of the macro based on the attached
  // decl's compound name since it doesn't match (the base name is the same).
  // Simply declaring `overloaded` wouldn't work - I'm not entirely convinced
  // that isn't just because of a macro expansion bug, but this works.
  MacroIntroducedDeclName named =
      MacroIntroducedDeclName::getNamed(introducedName);
  auto *roleAttr = MacroRoleAttr::create(
      ctx, /*atLoc=*/SourceLoc(), /*range=*/SourceRange(),
      MacroSyntax::Attached,
      /*lParenLoc=*/SourceLoc(), MacroRole::Peer, named,
      /*conformances=*/{}, /*rParenLoc=*/SourceLoc(), /*implicit=*/true);
  macro->getAttrs().add(roleAttr);

  // The definition refers back to this importer, so it can't be a global
  // shared between ASTContexts. Allocating it in the ASTContext ties its
  // lifetime to that of the macro decl.
  auto *safeFFImplMacro =
      ::new (ctx.Allocate(sizeof(SafeFFImplMacro), alignof(SafeFFImplMacro)))
          SafeFFImplMacro(*this);
  macro->setDefinition(MacroDefinition::forInternal(safeFFImplMacro));

  return macro;
}

void ClangImporter::Implementation::attachSafeFFImplPeerMacro(
    AbstractFunctionDecl *safeSwiftDecl, DeclName introducedPeerName) {
  // `_AddSafeFFImplPeer` is never declared in source. Synthesize the internal
  // macro decl, then let the generic AST plumbing attach it and register its
  // introduced names.
  MacroDecl *macro = createSafeFFImplMacroDecl(introducedPeerName);
  safeSwiftDecl->attachInternalMacro(macro, MacroRole::Peer);

  DLOG("Attached @" << InternalMacroName::AddSafeFFImplPeer << " to '"
                    << safeSwiftDecl->getNameStr() << "'\n");
}
