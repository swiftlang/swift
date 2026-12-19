//===--- ImporterImpl.h - Import Clang Modules: Implementation --*- C++ -*-===//
//
// This source file is part of the Swift.org open source project
//
// Copyright (c) 2014 - 2017 Apple Inc. and the Swift project authors
// Licensed under Apache License v2.0 with Runtime Library Exception
//
// See https://swift.org/LICENSE.txt for license information
// See https://swift.org/CONTRIBUTORS.txt for the list of Swift project authors
//
//===----------------------------------------------------------------------===//
//
// This file provides the implementation class definitions for the Clang
// module loader.
//
//===----------------------------------------------------------------------===//
#ifndef SWIFT_CLANG_IMPORTER_IMPL_H
#define SWIFT_CLANG_IMPORTER_IMPL_H

#include "ClangAdapter.h"
#include "ClangSourceBufferImporter.h"
#include "CxxUnsafetyReason.h"
#include "ImportEnumInfo.h"
#include "ImportName.h"
#include "SwiftLookupTable.h"
#include "swift/AST/ASTContext.h"
#include "swift/AST/CArrayProjection.h"
#include "swift/AST/Decl.h"
#include "swift/AST/ForeignErrorConvention.h"
#include "swift/AST/Identifier.h"
#include "swift/AST/LazyResolver.h"
#include "swift/AST/Module.h"
#include "swift/AST/RequirementSignature.h"
#include "swift/AST/Type.h"
#include "swift/Basic/Assertions.h"
#include "swift/Basic/FileTypes.h"
#include "swift/Basic/SourceLoc.h"
#include "swift/ClangImporter/ClangImporter.h"
#include "swift/ClangImporter/ClangImporterRequests.h"
#include "swift/ClangImporter/ClangModule.h"
#include "clang/AST/ASTContext.h"
#include "clang/AST/Decl.h"
#include "clang/AST/DeclCXX.h"
#include "clang/AST/RecursiveASTVisitor.h"
#include "clang/AST/Type.h"
#include "clang/AST/TypeOrdering.h"
#include "clang/Basic/IdentifierTable.h"
#include "clang/Basic/Specifiers.h"
#include "clang/Basic/TargetInfo.h"
#include "clang/Frontend/CompilerInstance.h"
#include "clang/Lex/MacroInfo.h"
#include "clang/Lex/Preprocessor.h"
#include "clang/Serialization/ModuleFileExtension.h"
#include "llvm/ADT/DenseMap.h"
#include "llvm/ADT/DenseSet.h"
#include "llvm/ADT/Hashing.h"
#include "llvm/ADT/PointerIntPair.h"
#include "llvm/ADT/PointerUnion.h"
#include "llvm/ADT/SmallSet.h"
#include "llvm/ADT/StringMap.h"
#include "llvm/ADT/TinyPtrVector.h"
#include "llvm/Support/Path.h"
#include <functional>
#include <type_traits>
#include <unordered_map>
#include <unordered_set>
#include <vector>

namespace clang {
class APValue;
class BuiltinType;
class DeclarationName;
class MangleContext;
class ObjCInterfaceDecl;
class ObjCMethodDecl;
class ObjCPropertyDecl;
class ParmVarDecl;
class Parser;
class QualType;
class TypedefNameDecl;
namespace serialization {
class ModuleFile;
} // namespace serialization
} // namespace clang

namespace swift {

class ClangDiagnosticConsumer;

class ASTContext;
class ClassDecl;
class ConstructorDecl;
class Decl;
class DeclContext;
class Expr;
class ExtensionDecl;
class FuncDecl;
class Identifier;
class Pattern;
class SubscriptDecl;
class ValueDecl;

/// Check whether the given declaration context is from a system module.
inline bool isInSystemModule(const DeclContext *D) {
  return cast<ClangModuleUnit>(D->getModuleScopeContext())->isSystemModule();
}

/// Describes the kind of conversion to apply to a constant value.
enum class ConstantConvertKind {
  /// No conversion required.
  None,
  /// Construct the given type from the constant value by calling
  /// init(rawValue:).
  Construction,
  /// Construct the given type from the constant value by force
  /// unwrapping the result of init(rawValue:).
  ConstructionWithUnwrap
};

/// Describes the kind of type import we're performing.
enum class ImportTypeKind {
  /// Import a type in its most abstract form, without any adjustment.
  Abstract,

  /// Import the underlying type of a typedef.
  Typedef,

  /// Import the type of a literal value.
  Value,

  /// Import the type of an Objective-C generic argument.
  ObjCCollectionElement,

  /// Import the declared type of a variable.
  Variable,
  
  /// Import the declared type of an audited variable.
  ///
  /// This is exactly like ImportTypeKind::Variable, except it
  /// disables wrapping CF class types in Unmanaged.
  AuditedVariable,

  /// Import the declared type of a struct or union field.
  RecordField,
  
  /// Import the result type of a function.
  ///
  /// This provides special treatment for 'void', among other things, and
  /// enables the conversion of bridged types.
  Result,

  /// Import the result type of an audited function.
  ///
  /// This is exactly like ImportTypeKind::Result, except it
  /// disables wrapping CF class types in Unmanaged.
  AuditedResult,

  /// Import the type of a function parameter.
  ///
  /// Special handling:
  /// * C and C++ pointers become `UnsafePointer?` or `UnsafeMutablePointer?`
  /// * C++ references become `UnsafePointer` or `UnsafeMutablePointer`
  /// * Bridging that requires type conversions is allowed.
  /// Parameters are always considered CF-audited.
  Parameter,

  /// Import the type of a special "completion handler" function parameter.
  CompletionHandlerParameter,

  /// Import the type of a parameter to a completion handler that can indicate
  /// a thrown error.
  ///
  /// Special handling:
  /// * _Nullable_result is treated as _Nonnull rather than _Nullable_result.
  CompletionHandlerResultParameter,

  /// Import the type of an ObjC property.
  ///
  /// This enables the conversion of bridged types. Properties are always
  /// considered CF-audited.
  Property,

  /// Import the type of an ObjC property accessor marked 'weak',
  /// 'assign', or 'unsafe_unretained'.
  ///
  /// Like Property, but doesn't allow bridging to a value type, since that
  /// would discard the ownership.
  PropertyWithReferenceSemantics,

  /// Import the underlying type of an enum.
  ///
  /// This provides special treatment for 'NSUInteger'.
  Enum
};

/// Flags which are extracted from an imported declaration to influence how its
/// type is imported. Typically used via \c ImportTypeAttrs to form an option
/// set.
///
/// \warning Do not use this as a random grab bag of flags to \c importType() .
/// This information is intended to be extracted and applied all at once.
enum class ImportTypeAttr : uint8_t {
  /// Type should be imported as though declaration was marked with
  /// \c __attribute__((noescape)) .
  NoEscape = 1 << 0,

  /// Type should be imported as though declaration was marked with
  /// \c __attribute__((swift_attr("@MainActor"))) .
  MainActor = 1 << 1,

  /// Type should be imported as though declaration was marked with
  /// \c __attribute__((swift_attr("@Sendable"))) .
  Sendable = 1 << 2,

  /// Type is in a declaration where it would be imported as Sendable by
  /// default. Currently used for completion handlers.
  DefaultsToSendable = 1 << 3,

  /// Import the type of a parameter declared with
  /// \c CF_RETURNS_RETAINED.
  ///
  /// This ensures that the parameter is not marked as Unmanaged.
  CFRetainedOutParameter = 1 << 4,

  /// Import the type of a parameter declared with
  /// \c CF_RETURNS_NON_RETAINED.
  ///
  /// This ensures that the parameter is not marked as Unmanaged.
  CFUnretainedOutParameter = 1 << 5,

  /// Type should be imported as though declaration was marked with
  /// \c __attribute__((swift_attr("sending"))) .
  Sending = 1 << 6,
};

/// Find and iterate over swift attributes embedded in the type
/// without looking through typealiases.
void findSwiftAttributes(
    clang::QualType type,
    llvm::function_ref<void(const clang::SwiftAttrAttr *)> callback);

/// Attributes which were set on the declaration and affect how its type is
/// imported.
///
/// \seeAlso ImportTypeAttr
using ImportTypeAttrs = OptionSet<ImportTypeAttr>;

/// Extracts the \c ImportTypeAttrs from a declaration.
///
/// \param D The declaration to extract attributes from.
/// \param isParam Is the declaration a function parameter? If so, additional
///        attributes will be imported.
ImportTypeAttrs getImportTypeAttrs(const clang::Decl *D, bool isParam = false);

/// Extract concurrency related attributes from a type.
///
/// \param SwiftContext The context.
/// \param importKind The kind of import being performed.
/// \param attrs The list to add the new attributes to.
/// \param type The type to extract attributes from.
void getConcurrencyAttrs(ASTContext &SwiftContext, ImportTypeKind importKind,
                         ImportTypeAttrs &attrs, clang::QualType type);

struct ImportDiagnostic {
  ImportDiagnosticTarget target;
  Diagnostic diag;
  clang::SourceLocation loc;

  ImportDiagnostic(ImportDiagnosticTarget target, Diagnostic diag,
                   clang::SourceLocation loc)
      : target(target), diag(std::move(diag)), loc(loc) {}

  bool operator==(const ImportDiagnostic &other) const {
    return target == other.target && loc == other.loc &&
           diag.getID() == other.diag.getID();
  }
};

/// Controls whether \p decl, when imported, should name the fully-bridged
/// Swift type or the original Clang type.
///
/// In either case we end up losing sugar at some uses sites, so this is more
/// about what the right default is.
static inline Bridgeability
getTypedefBridgeability(const clang::TypedefNameDecl *decl) {
  if (decl->hasAttr<clang::SwiftBridgedTypedefAttr>() ||
      decl->getUnderlyingType()->isBlockPointerType()) {
    return Bridgeability::Full;
  }
  return Bridgeability::None;
}

/// Describes the kind of the C type that can be mapped to a stdlib
/// swift type.
enum class MappedCTypeKind {
  UnsignedInt,
  SignedInt,
  UnsignedWord,
  SignedWord,
  FloatIEEEsingle,
  FloatIEEEdouble,
  FloatX87DoubleExtended,
  VaList,
  ObjCBool,
  ObjCSel,
  ObjCId,
  ObjCClass,
  CGFloat,
  Block,
};

/// Describes what to do with the C name of a type that can be mapped to
/// a Swift standard library type.
enum class MappedTypeNameKind {
  DoNothing,
  DefineOnly,
  DefineAndUse
};

/// Describes certain kinds of methods that need to be specially
/// handled by the importer.
enum class SpecialMethodKind {
  Regular,
  Constructor,
  NSDictionarySubscriptGetter
};

constexpr static const llvm::StringLiteral ProtocolSuffix = "Protocol";
constexpr static const llvm::StringLiteral CFTypeSuffix = "Ref";

/// Describes whether to classify a factory method as an initializer.
enum class FactoryAsInitKind {
  /// Infer based on name and type (the default).
  Infer,
  /// Treat as a class method.
  AsClassMethod,
  /// Treat as an initializer.
  AsInitializer
};

namespace importer {
struct PlatformAvailability {
private:
  /// The platform that compilation is targeting, or `nullopt` if the target
  /// triple does not correspond to a platform.
  std::optional<PlatformKind> platformKind;

public:
  /// Returns a non-optional `PlatformKind` corresponding to the platform name
  /// if the given platform should be considered for availability on imported
  /// declarations.
  std::optional<PlatformKind> platformKindIfRelevant(StringRef platform) const;

  /// Returns true when the given platform should be considered for
  /// availability on imported declarations.
  bool isPlatformRelevant(StringRef platform) const {
    return platformKindIfRelevant(platform).has_value();
  }

  /// Returns true when the given declaration with the given deprecation
  /// should be included in the cutoff of imported deprecated APIs marked
  /// unavailable.
  bool treatDeprecatedAsUnavailable(const clang::Decl *clangDecl,
                                    const llvm::VersionTuple &version,
                                    bool isAsync) const;

  /// The message to embed for implicitly unavailability if a deprecated
  /// API is now unavailable.
  std::string deprecatedAsUnavailableMessage;

  /// The message to embed for implicit async unavailability based on
  /// deprecation.
  std::string asyncDeprecatedAsUnavailableMessage;

  PlatformAvailability(const LangOptions &opts);

private:
  PlatformAvailability(const PlatformAvailability&) = delete;
  PlatformAvailability &operator=(const PlatformAvailability &) = delete;
};
} // namespace importer

using LookupTableMap =
    llvm::DenseMap<StringRef, std::unique_ptr<SwiftLookupTable>>;

/// The result of importing a clang type. It holds both the Swift Type
/// as well as a bool in which 'true' indicates either:
///   This is an Optional type.
///   This is a function type where the result type is an Optional.
/// It is otherwise 'false'.
class ImportedType {
  Type type;
  bool isIUO;

public:
  ImportedType() {
    type = Type();
    isIUO = false;
  }

  ImportedType(Type ty, bool implicitlyUnwrap)
      : type(ty), isIUO(implicitlyUnwrap) {
#if !defined(NDEBUG)
    if (implicitlyUnwrap) {
      assert(ty->getOptionalObjectType() || ty->getAs<AnyFunctionType>());
      if (!ty->getOptionalObjectType()) {
        auto fnTy = ty->castTo<AnyFunctionType>();
        assert(fnTy->getResult()->getOptionalObjectType());
      }
    }
#endif
  }

  Type getType() const { return type; }

  bool isImplicitlyUnwrapped() const { return isIUO; }

  // Allow a direct test in boolean contexts. It makes sense to base
  // this entirely on the type as the isIUO is meaningless for a null
  // type.
  explicit operator bool() const { return type.getPointer() != nullptr; }
};

/// Wraps a Clang source location with additional optional information used to
/// resolve it for diagnostics.
struct HeaderLoc {
  clang::SourceLocation clangLoc;
  SourceLoc fallbackLoc;
  const clang::SourceManager *sourceMgr;

  explicit HeaderLoc(clang::SourceLocation clangLoc,
                     SourceLoc fallbackLoc = SourceLoc(),
                     const clang::SourceManager *sourceMgr = nullptr)
    : clangLoc(clangLoc), fallbackLoc(fallbackLoc), sourceMgr(sourceMgr) {}
};

struct ImportDiagnosticTargetHasher {
  std::size_t operator()(const ImportDiagnosticTarget &target) const {
    return std::hash<void *>()(target.getOpaqueValue());
  }
};

struct ImportDiagnosticHasher {
  std::size_t operator()(const ImportDiagnostic &diag) const {
    return llvm::hash_combine(diag.target.getOpaqueValue(), diag.diag.getID(),
                              diag.loc.getHashValue());
  }
};

/// A foreign type that Swift code must not use and why.
class UnusableForeignType {
public:
  /// Why ClangImporter considers a type unusable from Swift.
  enum class Reason : uint8_t {
    /// A shared foreign reference type whose definition (or base's definition)
    /// is not reachable, so its retain/release operations cannot be resolved.
    UnreachableForeignReferenceType,

    /// A C++ record that cannot be used as a value because its destructor is
    /// protected.
    ProtectedDestructor,

    /// A C++ record that cannot be used as a value because its copy
    /// constructor is protected and it has no public move constructor.
    ProtectedCopyConstructor,

    /// A C++ record that cannot be used as a value because its move
    /// constructor is protected and it has no public copy constructor.
    ProtectedMoveConstructor,

    /// A non-trivial C++ record that is passed in registers because of
    /// `[[clang::trivial_abi]]`. Swift copies it bytewise and never destroys
    /// it.
    TrivialABICxxRecord,
  };

  /// Whether a C++ record that Swift copies and destroys field by field is
  /// unusable if one of its C++ base classes is unusable for \p reason.
  ///
  /// A reason is inherited when it applies to the base class subobject of a
  /// derived record as well as to values of the base class itself.
  static bool isInheritedByDerivedClasses(Reason reason) {
    switch (reason) {
    case Reason::UnreachableForeignReferenceType:
    case Reason::TrivialABICxxRecord:
      return true;
    case Reason::ProtectedDestructor:
    case Reason::ProtectedCopyConstructor:
    case Reason::ProtectedMoveConstructor:
      // The protected special members are accessible from the derived record,
      // which ClangImporter only imports if it can copy (or move) and destroy
      // its base class subobjects.
      return false;
    }
    llvm_unreachable("unhandled reason");
  }

private:
  llvm::PointerIntPair<NominalTypeDecl *, 3, Reason> declAndReason;

public:
  /// No unusable type.
  explicit UnusableForeignType() : declAndReason(nullptr, Reason()) {}

  UnusableForeignType(NominalTypeDecl *decl, Reason reason)
      : declAndReason(decl, reason) {
    ASSERT(decl && "use the default constructor for no type");
  }

  NominalTypeDecl *getDecl() const { return declAndReason.getPointer(); }
  Reason getReason() const { return declAndReason.getInt(); }

  explicit operator bool() const { return getDecl(); }
};

/// A declaration, or a type-checked expression and its context, to check for
/// unusable foreign types once type-checking is done.
class PendingUnusableForeignTypeCheck {
  llvm::PointerUnion<const Decl *, const Expr *> Node;
  /// The context of \c Node if it is an expression, and null otherwise.
  const DeclContext *ExprContext;

public:
  explicit PendingUnusableForeignTypeCheck(const Decl *D)
      : Node(D), ExprContext(nullptr) {
    ASSERT(D && "Decl must not be null");
  }

  explicit PendingUnusableForeignTypeCheck(const Expr *E, const DeclContext *DC)
      : Node(E), ExprContext(DC) {
    ASSERT(E && DC && "Expr and DeclContext must not be null");
  }

  /// Returns the declaration to check, or null if this checks an expression.
  const Decl *getDecl() const { return llvm::dyn_cast<const Decl *>(Node); }

  /// Returns the expression to check and its context, or two nulls if this
  /// checks a declaration.
  std::pair<const Expr *, const DeclContext *> getExpr() const {
    if (auto *expr = llvm::dyn_cast<const Expr *>(Node))
      return {expr, ExprContext};
    return {nullptr, nullptr};
  }
};

/// A fixed-size cache of canonical types known not to expose unusable foreign
/// types, for diagnosing a batch of uses. Types can be evicted, so a type that
/// is not in the cache may or may not expose an unusable type.
class UsableForeignTypeCache {
  static constexpr unsigned NumSlots = 256;
  const TypeBase *Slots[NumSlots] = {};

  static unsigned getSlot(CanType type) {
    return llvm::DenseMapInfo<const TypeBase *>::getHashValue(
               type.getPointer()) %
           NumSlots;
  }

public:
  bool contains(CanType type) const {
    ASSERT(type && "a null type would match an empty slot");
    return Slots[getSlot(type)] == type.getPointer();
  }

  void insert(CanType type) {
    ASSERT(type && "a null type would match an empty slot");
    Slots[getSlot(type)] = type.getPointer();
  }
};

/// Implementation of the Clang importer.
class LLVM_LIBRARY_VISIBILITY ClangImporter::Implementation final
  : public LazyMemberLoader,
    public LazyConformanceLoader
{
  friend class ClangImporter;
  using Version = importer::ImportNameVersion;

public:
  Implementation(ASTContext &ctx, DependencyTracker *dependencyTracker);
  ~Implementation() override;

  void setDWARFImporterDelegate(DWARFImporterDelegate *dwarfImporterDelegate) {
    DWARFImporter = dwarfImporterDelegate;
  }

  class DiagnosticWalker : public clang::RecursiveASTVisitor<DiagnosticWalker> {
  public:
    DiagnosticWalker(ClangImporter::Implementation &Impl);
    bool TraverseDecl(clang::Decl *D);
    bool TraverseParmVarDecl(clang::ParmVarDecl *D);
    // Import diagnostics are never attached to anything in a function body or
    // constructor initializer, so only walk the signature. This also avoids
    // deserializing bodies of functions from modules.
    bool TraverseFunctionDecl(clang::FunctionDecl *D) {
      return traverseFunctionSignature(D);
    }
    bool TraverseCXXMethodDecl(clang::CXXMethodDecl *D) {
      return traverseFunctionSignature(D);
    }
    bool TraverseCXXConstructorDecl(clang::CXXConstructorDecl *D) {
      return traverseFunctionSignature(D);
    }
    bool TraverseCXXDestructorDecl(clang::CXXDestructorDecl *D) {
      return traverseFunctionSignature(D);
    }
    bool TraverseCXXConversionDecl(clang::CXXConversionDecl *D) {
      return traverseFunctionSignature(D);
    }
    bool TraverseCXXDeductionGuideDecl(clang::CXXDeductionGuideDecl *D) {
      return traverseFunctionSignature(D);
    }
    bool VisitDecl(clang::Decl *D);
    bool VisitMacro(const clang::MacroInfo *MI);
    bool VisitObjCObjectPointerType(clang::ObjCObjectPointerType *T);
    bool VisitType(clang::Type *T);

  private:
    bool traverseFunctionSignature(clang::FunctionDecl *D);

    Implementation &Impl;
    clang::SourceLocation TypeReferenceSourceLocation;
  };

  /// Swift AST context.
  ASTContext &SwiftContext;

  /// Shared CAS instance from the swift CompilerInstance.
  std::shared_ptr<llvm::cas::ObjectStore> CAS;
  /// Shared ActionCache instance from the swift CompilerInstance.
  std::shared_ptr<llvm::cas::ActionCache> ResultCache;

  // Associates a vector of import diagnostics with a ClangNode
  std::unordered_map<ImportDiagnosticTarget, std::vector<ImportDiagnostic>,
                     ImportDiagnosticTargetHasher>
      ImportDiagnostics;

  // Tracks the set of import diagnostics already produced for deduplication
  // purposes.
  std::unordered_set<ImportDiagnostic, ImportDiagnosticHasher>
      CollectedDiagnostics;

  // Tracks which function templates have already had a diagnostic emitted,
  // to avoid duplicate diagnostics across instantiations.
  llvm::DenseSet<std::pair<const clang::FunctionDecl *, DiagID>>
      DiagnosedTemplateDiagnostics;

  // Tracks already-emitted diagnostics associated with template arguments
  // (e.g., from a malformed SWIFT_SELF_CONTAINED_IF) to avoid duplicate
  // diagnostics.
  llvm::DenseSet<
      std::pair<const clang::ClassTemplateSpecializationDecl *, unsigned>>
      DiagnosedConditionalAttrParams;

  const bool ImportForwardDeclarations;
  const bool DisableSwiftBridgeAttr;
  const bool BridgingHeaderExplicitlyRequested;
  const bool BridgingHeaderIsInternal;
  const bool DisableOverlayModules;
  const bool EnableClangSPI;

  const CArrayProjection VisibleCArrayProjection;

  bool IsReadingBridgingPCH;
  llvm::SmallVector<clang::serialization::SubmoduleID, 2> PCHImportedSubmodules;

  const Version CurrentVersion;

  static constexpr llvm::StringLiteral moduleImportBufferName =
      "<swift-imported-modules>";
  static constexpr llvm::StringLiteral bridgingHeaderBufferName =
      "<bridging-header-import>";
  /// The name of system vfsoverlay.
  static constexpr llvm::StringLiteral clangSystemVFSOverlayName =
      "<clang-system-vfs-overlay>";

private:
  DiagnosticWalker Walker;

  /// The Swift lookup tables, per module.
  ///
  /// Annoyingly, we list this table early so that it gets torn down after
  /// the underlying Clang instances that reference it
  /// (through the Swift name lookup module file extension).
  LookupTableMap LookupTables;

  /// A helper class used to bring Clang buffers into Swift's SourceManager
  /// for the purpose of emitting diagnostics.
  ///
  /// Listed early so that it gets torn down after the underlying Clang
  /// instances that also use these buffers.
  importer::ClangSourceBufferImporter BuffersForDiagnostics;

  /// The fake buffer used to import modules.
  ///
  /// \see getNextIncludeLoc
  clang::FileID DummyIncludeBuffer;

  /// A count of the number of load module operations.
  ///
  /// \see getNextIncludeLoc
  unsigned IncludeCounter = 0;

  /// Generate a dummy Clang source location for header includes and module
  /// imports.
  ///
  /// These have to be unique and valid or Clang gets very confused.
  clang::SourceLocation getNextIncludeLoc();

  /// Used to avoid running the AST verifier over the same declarations.
  size_t VerifiedDeclsCounter = 0;

  /// Clang compiler invocation.
  std::shared_ptr<clang::CompilerInvocation> Invocation;

  /// Clang compiler instance, which is used to actually load Clang
  /// modules.
  std::unique_ptr<clang::CompilerInstance> Instance;

  /// The Swift diagnostic consumer installed on \c Instance. Clang may wrap
  /// the consumer in a \c ChainedDiagnosticConsumer (e.g. when
  /// -serialize-diagnostics is given), so the diagnostics engine's client
  /// must not be assumed to be a \c ClangDiagnosticConsumer. Owned by the
  /// diagnostics engine of \c Instance.
  ClangDiagnosticConsumer *DiagClient = nullptr;

  /// Clang compiler action, which is used to actually run the
  /// parser.
  std::unique_ptr<clang::FrontendAction> Action;

  /// Clang parser, which is used to load textual headers.
  std::unique_ptr<clang::Parser> Parser;

  /// Clang parser, which is used to load textual headers.
  std::unique_ptr<clang::MangleContext> Mangler;

  /// Clang arguments used to create the Clang invocation.
  std::vector<std::string> ClangArgs;

  /// Mapping from Clang swift_attr attribute text to the Swift source file(s)
  /// that contain that attribute text.
  ///
  /// These are re-used when parsing the Swift attributes on import.
  llvm::StringMap<llvm::TinyPtrVector<SourceFile *>> ClangSwiftAttrSourceFiles;

public:
  /// The Swift lookup table for the bridging header.
  std::unique_ptr<SwiftLookupTable> BridgingHeaderLookupTable;

  using ImportedDeclsKey = std::pair<const clang::Decl *, Version>;

private:
  /// Mapping of already-imported declarations, and whether each import is
  /// complete. An importer may cache a declaration before it is completely
  /// imported, so that recursive imports find it instead of looping.
  llvm::DenseMap<ImportedDeclsKey, llvm::PointerIntPair<Decl *, 1, bool>>
      ImportedDecls;

public:
  /// Returns the cached import of \p key, which is null if the declaration
  /// could not be imported, or std::nullopt if nothing is cached (or if
  /// \p requireCompletelyImported and the cached import is not complete).
  std::optional<Decl *>
  findImportedDecl(ImportedDeclsKey key,
                   bool requireCompletelyImported = false) const {
    auto it = ImportedDecls.find(key);
    if (it == ImportedDecls.end())
      return std::nullopt;
    if (requireCompletelyImported && !it->second.getInt())
      return std::nullopt;
    return it->second.getPointer();
  }

  /// Caches \p decl as the import of \p key, replacing any cached import.
  ///
  /// Pass \p isComplete false to cache \p decl before it is completely
  /// imported, then call \c markImportedDeclComplete once it is.
  void cacheImportedDecl(ImportedDeclsKey key, Decl *decl,
                         bool isComplete = true) {
    ImportedDecls[key] = {decl, isComplete};
  }

  /// Marks the import cached for \p key complete, if any.
  void markImportedDeclComplete(ImportedDeclsKey key) {
    auto it = ImportedDecls.find(key);
    if (it != ImportedDecls.end())
      it->second.setInt(true);
  }

  /// Caches \p decl as the complete import of \p key, unless another import
  /// is already cached. Returns the cached import.
  Decl *cacheImportedDeclIfAbsent(ImportedDeclsKey key, Decl *decl) {
    auto it = ImportedDecls.try_emplace(key, decl, true).first;
    return it->second.getPointer();
  }

  void eraseImportedDecl(ImportedDeclsKey key) { ImportedDecls.erase(key); }

  size_t getNumImportedDecls() const { return ImportedDecls.size(); }

  /// Calls \p fn on each non-null imported declaration and its key.
  void forEachImportedDecl(
      llvm::function_ref<void(ImportedDeclsKey, Decl *)> fn) const {
    for (auto &entry : ImportedDecls)
      if (auto *decl = entry.second.getPointer())
        fn(entry.first, decl);
  }

  /// Maps a canonical declaration and a type that only appears \em elsewhere
  /// in its redeclaration chain to the declaration that should be used as part
  /// of its \c ImportedDecls cache key. See \c getImportedDeclsKey()
  /// for details.
  llvm::DenseMap<std::pair<const clang::Decl *, clang::QualType>,
                 const clang::NamedDecl *> AltCanonDecls;

  /// Per-module count of Clang decls actually deserialized (materialized) into
  /// the shared ASTContext, keyed by the owning serialized module. Populated by
  /// the deserialization listener's DeclRead callback only when
  /// \c CollectMemoryStats is set; used to attribute in-RAM AST cost per module
  /// (the deserialized AST bytes themselves live in one shared allocator and
  /// cannot be split).
  llvm::DenseMap<const clang::serialization::ModuleFile *, uint64_t>
      MaterializedDeclsPerModule;

  /// When set, the deserialization listener records per-module materialized decl
  /// counts. Enabled by \c -stats-output-dir or \c -print-clang-stats; off by
  /// default to avoid per-decl overhead in normal builds.
  bool CollectMemoryStats = false;

  /// The set of "special" typedef-name declarations, which are
  /// mapped to specific Swift types.
  ///
  /// Normal typedef-name declarations imported into Swift will maintain
  /// equality between the imported declaration's underlying type and the
  /// import of the underlying type. A typedef-name declaration is special
  /// when this is not the case, e.g., Objective-C's "BOOL" has an underlying
  /// type of "signed char", but is mapped to a special Swift struct type
  /// ObjCBool.
  llvm::SmallDenseMap<const clang::TypedefNameDecl *, MappedTypeNameKind, 16>
    SpecialTypedefNames;

  /// Provide a single extension point for any given type per clang
  /// submodule
  llvm::DenseMap<std::pair<NominalTypeDecl *, const clang::Module *>,
                 ExtensionDecl *> extensionPoints;

  /// Typedefs that we should not be importing.  We should be importing
  /// underlying decls instead.
  llvm::DenseSet<const clang::Decl *> SuperfluousTypedefs;

  /// Tag decls whose typedefs were imported instead.
  ///
  /// \sa SuperfluousTypedefs
  llvm::DenseSet<const clang::Decl *> DeclsWithSuperfluousTypedefs;

  /// Mapping of already-imported declarations from protocols, which
  /// can (and do) get replicated into classes.
  llvm::DenseMap<std::tuple<const clang::Decl *, DeclContext *, Version>,
                 Decl *> ImportedProtocolDecls;

  /// Mapping from identifiers to the set of macros that have that name along
  /// with their corresponding Swift declaration.
  ///
  /// Multiple macro definitions can map to the same declaration if the
  /// macros are identically defined.
  llvm::DenseMap<Identifier,
                 SmallVector<std::pair<const clang::MacroInfo *, ValueDecl *>,
                             2>>
    ImportedMacros;

  // Mapping from macro to value for macros that expand to constant values.
  llvm::DenseMap<const clang::MacroInfo *, std::pair<clang::APValue, Type>>
    ImportedMacroConstants;

  // Mapping from imported types to their raw value types.
  llvm::DenseMap<const NominalTypeDecl *, Type> RawTypes;

  /// Why a declaration was given an implicit '@unsafe' by the lifetime
  /// inference in VisitFunctionDecl, for diagnostics.
  ///
  /// Recorded where the attribute is added rather than recomputed later: the
  /// conditions depend on local state of the import (which annotations were
  /// skipped, which parameters were annotated) that cannot be re-derived from
  /// the Clang declaration alone. Recording keeps the reason and the verdict on
  /// the same code path, as elsewhere.
  llvm::DenseMap<const Decl *, Diagnostic> LifetimeUnsafetyReasons;

  /// The functions, or function templates, already diagnosed for a redundant
  /// SWIFT_RETURNS_INDEPENDENT_VALUE. A function is imported once per Swift
  /// version, and every instantiation of a template shares its annotation.
  llvm::DenseSet<const clang::FunctionDecl *>
      DiagnosedRedundantReturnsIndependentValue;

  /// The declarations, or templates, with SWIFT_NOESCAPE annotations that were
  /// already diagnosed. Unannotated declarations are not recorded.
  llvm::DenseSet<const clang::Decl *> CheckedNoEscapeAnnotations;

  /// The locations of the SWIFT_STABLE_VIEW annotations already diagnosed. A
  /// declaration can be imported more than once, and every template
  /// instantiation has its own copy of the annotation at the same location.
  llvm::DenseSet<clang::SourceLocation> DiagnosedStableViewAttrs;

  /// Whether a diagnostic about the SWIFT_STABLE_VIEW annotation \p attr should
  /// be emitted, i.e. it has not been diagnosed yet. Records it as diagnosed.
  bool shouldDiagnoseStableView(const clang::SwiftAttrAttr *attr);

  /// Warn that the SWIFT_STABLE_VIEW annotation \p attr is ignored because it
  /// is not on a function.
  void diagnoseMisplacedStableView(const clang::SwiftAttrAttr *attr);

  // Caches used by ObjCInterfaceAndImplementationRequest.
  llvm::DenseMap<Decl *, Decl *> ImplementationsByInterface;
  llvm::DenseMap<Decl *, llvm::TinyPtrVector<Decl*>> InterfacesByImplementation;

  clang::CompilerInstance *getClangInstance() {
    return Instance.get();
  }

  /// Writes the mangled name of \p clangDecl to \p os.
  static void getMangledName(clang::MangleContext *mangler,
                             const clang::NamedDecl *clangDecl,
                             raw_ostream &os);

  /// Writes the Itanium mangled name (even on platforms that do not use Itanium
  /// mangling, such as Windows) of \p clangDecl to \p os.
  static void getItaniumMangledName(const clang::NamedDecl *clangDecl,
                                    raw_ostream &os);

private:
  /// The Importer may be configured to load modules of a different OS Version
  /// than the underlying Swift compilation. This is the `TargetOptions`
  /// corresponding to the instantiating Swift compilation's triple. These are
  /// to be used by all IRGen/CodeGen clients of `ClangImporter`.
  std::unique_ptr<clang::TargetInfo> CodeGenTargetInfo;
  /// - Important: Do not access directly. This field exists only to make sure
  ///   we own the target options stored in `CodeGenTargetInfo` because
  ///   `clang::TargetOptions` no longer co-owns them:
  ///   https://github.com/llvm/llvm-project/pull/106271.
  std::unique_ptr<clang::TargetOptions> TargetOpts;
  std::unique_ptr<clang::CodeGenOptions> CodeGenOpts;

  /// Sets the target & code generation options for use by IRGen/CodeGen
  /// clients of `ClangImporter`. If `CI` is null, the data is drawn from the
  /// importer's invocation. When `IRGenOpts` is non-null, also applies the
  /// AST-affecting CodeGen configuration (optimization level, debug info, ...)
  /// to the Clang invocation and, if distinct, the IRGen-facing copy.
  void configureOptionsForCodeGen(clang::DiagnosticsEngine &Diags,
                                  const IRGenOptions *IRGenOpts,
                                  clang::CompilerInvocation *CI = nullptr);

  clang::TargetInfo &getCodeGenTargetInfo() const { return *CodeGenTargetInfo; }

  clang::CodeGenOptions &getCodeGenOptions() const;

private:
  /// Generation number that is used for crude versioning.
  ///
  /// This value is incremented every time a new module is imported.
  unsigned Generation = 1;

  void bumpGeneration() {
    ++Generation;
    SwiftContext.bumpGeneration();
  }

public:
  /// Keep track of subscript declarations based on getter/setter
  /// pairs.
  llvm::DenseMap<std::pair<FuncDecl *, FuncDecl *>, SubscriptDecl *> Subscripts;

  llvm::DenseMap<
      NominalTypeDecl *,
      llvm::DenseMap<llvm::StringRef, std::pair<FuncDecl *, FuncDecl *>>>
      GetterSetterMap;

  llvm::SmallPtrSet<const clang::Decl *, 1> synthesizedAndAlwaysVisibleDecls;

  /// For virtual methods of foreign reference types, whenever a virtual thunk
  /// is generated, keep track of the original C++ method.
  llvm::DenseMap<const FuncDecl *, FuncDecl *> virtualThunkToOriginal;

  /// For constructors of foreign reference types, whenever a static factory
  /// is synthesized, keep track of the C++ constructor it calls.
  llvm::DenseMap<const clang::CXXMethodDecl *, const clang::CXXConstructorDecl *>
      foreignReferenceFactoryToOriginalConstructor;

  /// Accessors, operator functions and function template specialization thunks
  /// synthesized around an imported function, mapped back to it.
  llvm::DenseMap<const ValueDecl *, ValueDecl *> forwardingSources;

  /// The C++ methods built by
  /// \c SwiftDeclSynthesizer::synthesizeCXXForwardingMethod() , keyed by its
  /// arguments (with flags packed into one integer).
  llvm::DenseMap<
      std::tuple<const clang::CXXRecordDecl *, const clang::CXXRecordDecl *,
                 const clang::CXXMethodDecl *, uint8_t>,
      clang::CXXMethodDecl *>
      synthesizedForwardingMethods;

  /// The C++ method that \p method , if it was built by
  /// \c SwiftDeclSynthesizer::synthesizeCXXForwardingMethod() , forwards to.
  /// This scans \c synthesizedForwardingMethods , so keep it off hot paths.
  const clang::CXXMethodDecl *
  getForwardedCXXMethod(const clang::CXXMethodDecl *method) const {
    for (const auto &[key, forwarding] : synthesizedForwardingMethods)
      if (forwarding == method)
        return std::get<2>(key);
    return nullptr;
  }

private:
  // Keep track of the decls that were already cloned for this specific class.
  llvm::DenseMap<std::pair<ValueDecl *, DeclContext *>, ValueDecl *>
      clonedBaseMembers;

  // Map all cloned methods back to the original member
  llvm::DenseMap<ValueDecl *, ValueDecl *> clonedMembers;
  llvm::DenseSet<const ValueDecl *> membersSynthesizedPerType;

public:
  /// Attempt to lookup and import the synthesized .pointee computed property.
  /// It also synthesizes __operatorStar(), which is used as the getter and
  /// setter for .pointee.
  //
  /// Requires that \a Record is a (Swift) StructDecl and is imported from
  /// a CXXRecordDecl.
  //
  /// This function is idempotent, and if successful, ensures the synthesized
  /// .pointee and __operatorStar() methods that it returns are members of \a
  /// Record.
  std::tuple<VarDecl *, FuncDecl *, FuncDecl *>
  lookupAndImportPointeeAndOperatorStar(NominalTypeDecl *Record);

  /// Attempt to lookup and import the synthesized .pointee computed property.
  ///
  /// Requires that \a Record is a (Swift) StructDecl or ClassDecl that is
  /// imported from a CXXRecordDecl.
  ///
  /// This function is idempotent, and if successful, ensures the synthesized
  /// .pointee that it returns are members of \a Record.
  VarDecl *lookupAndImportPointee(NominalTypeDecl *Record);

  /// Attempt to lookup and import the synthesized .successor() method.
  ///
  /// Requires that \a Record is a (Swift) StructDecl and is imported from
  /// a CXXRecordDecl.
  ///
  /// This function is idempotent, and if successful, ensures the synthesized
  /// .successor() that it returns is a member of \a Record.
  FuncDecl *lookupAndImportSuccessor(NominalTypeDecl *Record);

  /// Attempt to lookup and import the synthesized .subscript members.
  ///
  /// Requires that \a Record is imported from a CXXRecordDecl.
  ///
  /// This function is idempotent, and if successful, ensures the synthesized
  /// .subscript that it returns is a member of \a Record.
  ///
  /// If \a noSynthesize is set to true, then no .subscript members will be
  /// synthesized, and an empty result will be cached. This parameter exists
  /// specifically to support the prevention of .subscript synthesis for types
  /// that conform to CxxDictionary, so that the Cxx overlay can provide its
  /// own implementation of .subscript that returns a nil value instead of
  /// default-initializing a new entry when given a non-existent key.
  llvm::ArrayRef<SubscriptDecl *>
  lookupAndImportSubscripts(NominalTypeDecl *Struct, bool noSynthesize = false);

  /// Attempt to lookup and import the synthesized __convertToBool() method.
  ///
  /// Requires that \a Record is a (Swift) StructDecl and is imported from
  /// a CXXRecordDecl.
  ///
  /// This function is idempotent, and if successful, ensures the synthesized
  /// __convertToBool() that it returns is a member of \a Record.
  FuncDecl *lookupAndImportOperatorBool(NominalTypeDecl *Struct);

  /// Attempt to synthesize and import the static factories of a C++ foreign
  /// reference type as Swift initializers, one for each constructor.
  ///
  /// Returns nothing unless \a Record is imported from a CXXRecordDecl, or if
  /// it already provides its own SWIFT_NAME(init(...)) factories.
  ///
  /// This function is idempotent, and if successful, ensures the synthesized
  /// factories that it returns are members of \a Record.
  llvm::ArrayRef<ValueDecl *> lookupAndImportFRTFactories(ClassDecl *Record);

  /// Attempt to synthesize and import the initializer of a std::function that
  /// takes a Swift closure.
  ///
  /// Returns null unless \a Struct is imported from a std::function.
  ///
  /// This function is idempotent, and if successful, ensures the synthesized
  /// initializer that it returns is a member of \a Struct.
  ConstructorDecl *lookupAndImportClosureInit(StructDecl *Struct);

  /// Attempt to synthesize and import the initializers of \a Struct, imported
  /// from a union, that each initialize one of its fields.
  ///
  /// This function is idempotent, and if successful, ensures the synthesized
  /// initializers that it returns are members of \a Struct.
  llvm::ArrayRef<ValueDecl *>
  lookupAndImportUnionFieldInits(StructDecl *Struct);

  /// Attempt to synthesize and import the init() of \a Struct that
  /// zero-initializes its storage, if it needs one.
  ///
  /// This function is idempotent, and if successful, ensures the synthesized
  /// initializer that it returns is a member of \a Struct.
  ConstructorDecl *lookupAndImportZeroInit(StructDecl *Struct);

  /// Attempt to synthesize and import the memberwise initializer of \a Struct,
  /// if it gets one.
  ///
  /// This function is idempotent, and if successful, ensures the synthesized
  /// initializer that it returns is a member of \a Struct.
  ConstructorDecl *lookupAndImportMemberwiseInit(StructDecl *Struct);

  /// Define \a ctor if it is a defaulted or inheriting constructor that Clang
  /// has declared but not defined, so that it can be called from Swift.
  ///
  /// Clang only defines these by itself when they are ODR-used from C++.
  void defineConstructorIfNeeded(const clang::CXXConstructorDecl *ctor);

  /// Declare the constructors of \a record that Clang only declares when they
  /// are needed, so that they are among \a record's members.
  void declareImplicitConstructors(const clang::CXXRecordDecl *record);

  /// Info about a Clang record decl possibly annotated with REFCOUNTED_PTR.
  ///
  /// Records three pieces of information: the name of the toRawPtr operation,
  /// the toRawPtr method decl, and the toSmartPtr constructor decl; as well as
  /// any errors associated with those decls.
  class RefCountedPtrInfo {
  public:
    /// The kinds of errors associated with toRawPtr and toSmartPtr
    enum class Error : uint8_t {
      NoError = 0,
      Missing,
      LookupFailure,
      LookupAmbiguity,
      NotAFunction,
      WrongSignature,
      /// The annotation has not been validated yet.
      NotYetValidated,
    };

  private:
    StringRef toRawPtrName;
    llvm::PointerIntPair<ValueDecl *, 3, Error> toRawPtrAndError;
    llvm::PointerIntPair<ConstructorDecl *, 3, Error> toSmartPtrAndError;

  public:
    /// An annotation that has not been validated yet.
    RefCountedPtrInfo()
        : toRawPtrAndError(nullptr, Error::NotYetValidated),
          toSmartPtrAndError(nullptr, Error::NotYetValidated) {}

    /// A record that is not annotated with SWIFT_REFCOUNTED_PTR
    static RefCountedPtrInfo notAnnotated() {
      return {"", nullptr, Error::NoError, nullptr, Error::Missing};
    }

    /// An annotation that does not name a ToRawPointer function
    static RefCountedPtrInfo missingRawPtr() {
      return {"", nullptr, Error::Missing, nullptr, Error::NoError};
    }

    /// \p toRawPtr is what looking up the ToRawPointer function \p
    /// toRawPtrName found, if anything. If it is not a function, the
    /// ToRawPointer error is NotAFunction rather than \p toRawPtrError.
    RefCountedPtrInfo(StringRef toRawPtrName, ValueDecl *toRawPtr,
                      Error toRawPtrError, ConstructorDecl *toSmartPtr,
                      Error toSmartPtrError)
        : toRawPtrName(toRawPtrName), toRawPtrAndError(toRawPtr, toRawPtrError),
          toSmartPtrAndError(toSmartPtr, toSmartPtrError) {
      if (toRawPtr && !isa<FuncDecl>(toRawPtr))
        toRawPtrAndError.setInt(Error::NotAFunction);
    }

    bool isValidated() const {
      return toRawPtrAndError.getInt() != Error::NotYetValidated;
    }

    /// Whether the record is not a valid SWIFT_REFCOUNTED_PTR, including when
    /// it is not annotated at all.
    bool hasError() const {
      return toRawPtrAndError.getInt() != Error::NoError ||
             toSmartPtrAndError.getInt() != Error::NoError;
    }

    StringRef getToRawPtrName() const { return toRawPtrName; }

    /// The ToRawPointer function, or null if hasError().
    FuncDecl *getToRawPtr() const {
      return hasError() ? nullptr
                        : cast<FuncDecl>(toRawPtrAndError.getPointer());
    }

    /// The constructor that converts a foreign reference to the smart pointer,
    /// used by SILGen for implicit bridging, or null if hasError().
    ConstructorDecl *getToSmartPtr() const {
      return hasError() ? nullptr : toSmartPtrAndError.getPointer();
    }

    /// Emits a note on \p decl for each error in its annotation. Returns true
    /// if it emitted any.
    bool diagnose(Implementation &Impl, const clang::TagDecl *decl) const;
  };

  /// Validate the SWIFT_REFCOUNTED_PTR annotation of \a Record, if any.
  RefCountedPtrInfo validateRefCountedPtr(NominalTypeDecl *Record);

  /// Attempt to lookup and import the synthesized .asReference property of a
  /// valid SWIFT_REFCOUNTED_PTR smart pointer, or of a C++ struct that
  /// publicly inherits from one without being annotated itself.
  VarDecl *lookupAndImportAsReference(NominalTypeDecl *Record);

  /// The importer's state for one Clang record: the Swift type imported from
  /// it, and the members synthesized for that type lazily.
  ///
  /// Allocated in the ASTContext and never moved, so references to it remain
  /// valid across imports, which may create more records' infos.
  struct ClangRecordInfo {
    /// A lazily computed declaration, or null if there is none. Once set to
    /// a declaration, this cannot be set again.
    template <typename T>
    class LazyMember {
      /// The decl pointer and a spare bit that records whether it has been set.
      llvm::PointerIntPair<T *, 1, bool> value;

    public:
      bool isLoaded() const { return value.getInt(); }
      T *get() const {
        ASSERT(isLoaded());
        return value.getPointer();
      }
      void set(T *decl) {
        ASSERT((!isLoaded() || !value.getPointer()) && "decl already set");
        value.setPointerAndInt(decl, true);
      }
    };

    /// A lazily computed, fixed size array of declarations, allocated in the
    /// Swift ASTContext. Once set to non-empty, this cannot be set again.
    template <typename T>
    class LazyFixedArray {
      /// The elements and a spare bit that records whether they have been set.
      llvm::PointerIntPair<T *const *, 1, bool> data;
      uint32_t size = 0;

    public:
      bool isLoaded() const { return data.getInt(); }

      ArrayRef<T *> getElements() const {
        ASSERT(isLoaded());
        return {data.getPointer(), size};
      }

      void setEmpty() {
        ASSERT((!isLoaded() || size == 0) && "decls already non-empty");
        data.setPointerAndInt(nullptr, true);
        size = 0;
      }

      /// Copies \p decls into the ASTContext, and returns the copy.
      ArrayRef<T *> setElements(const ASTContext &ctx, ArrayRef<T *> decls) {
        if (decls.empty()) {
          setEmpty();
          return {};
        }
        ASSERT((!isLoaded() || size == 0) && "overwriting non-empty decls");
        auto copy = ctx.AllocateCopy(decls);
        data.setPointerAndInt(copy.data(), true);
        size = copy.size();
        return copy;
      }
    };

    /// The Swift type imported from the record. Set by VisitRecordDecl.
    NominalTypeDecl *nominal = nullptr;

    /// .pointee, and the __operatorStar() and mutating __operatorStar() it is
    /// built on, which are only valid once pointee is loaded.
    LazyMember<VarDecl> pointee;
    FuncDecl *operatorStar = nullptr;
    FuncDecl *mutatingOperatorStar = nullptr;

    LazyMember<FuncDecl> successor;
    LazyMember<FuncDecl> operatorBool;
    LazyMember<VarDecl> asReference;
    LazyFixedArray<SubscriptDecl> subscripts;

    /// The synthesized initializers that come one per C++ constructor (static
    /// factories of a ClassDecl) or one per field (initializers of a StructDecl
    /// imported from a union).
    LazyFixedArray<ValueDecl> synthesizedInits;

    /// The initializer of a std::function that takes a Swift closure.
    LazyMember<ConstructorDecl> closureInit;

    /// The init() of a struct that zero-initializes its storage.
    LazyMember<ConstructorDecl> zeroInit;

    /// The memberwise initializer of a struct.
    LazyMember<ConstructorDecl> memberwiseInit;

    RefCountedPtrInfo refCountedPtr;

    bool hasMemberwiseInitializer = false;
    bool hasZeroInitializableStorage = false;
  };
  static_assert(std::is_trivially_destructible_v<ClangRecordInfo>,
                "ClangRecordInfo is allocated in the ASTContext");

  /// Returns the info for \a record, creating it if needed.
  ClangRecordInfo &getRecordInfo(const clang::RecordDecl *record);

  /// Returns the info for the record that \a nominal is imported from,
  /// creating it if needed.
  ClangRecordInfo &getRecordInfo(const NominalTypeDecl *nominal) {
    return getRecordInfo(cast<clang::RecordDecl>(nominal->getClangDecl()));
  }

  /// Resets the info for \a record, if any, e.g., when its import fails.
  void resetRecordInfo(const clang::RecordDecl *record);

private:
  /// The info for each Clang record that the importer has visited, keyed by
  /// the record's canonical declaration.
  llvm::DenseMap<const clang::RecordDecl *, ClangRecordInfo *> ImportedRecords;

public:
  /// Cache of synthesized derived-to-base pointer upcast functions,
  /// keyed by the (derived, base) C++ record pair.
  llvm::DenseMap<
      std::pair<const clang::CXXRecordDecl *, const clang::CXXRecordDecl *>,
      FuncDecl *>
      synthesizedBaseCastFunctions;

  llvm::DenseMap<const clang::ParmVarDecl*, FuncDecl*> defaultArgGenerators;

  bool isDefaultArgSafeToImport(const clang::ParmVarDecl *param);

  static bool needsClosureConstructor(const clang::CXXRecordDecl *recordDecl);

  static bool isSwiftFunctionWrapper(const clang::RecordDecl *decl);

  ValueDecl *importBaseMemberDecl(ValueDecl *decl, DeclContext *newContext,
                                  ClangInheritanceInfo inherit);

  /// Like three-arg \c importBaseMemberDecl() , but clones only the indicated
  /// \p projection .
  /// If \p memberAccess is given, it is used in place of the access \p decl
  /// was declared with.
  ValueDecl *
  importBaseMemberDecl(ValueDecl *decl, DeclContext *newContext,
                       ClangInheritanceInfo inherit,
                       CArrayProjection projection,
                       std::optional<AccessLevel> memberAccess = std::nullopt);

  /// Returns the operator that was synthesized from \p decl , a function
  /// imported from a C++ operator (so its name starts with `__operator`), or
  /// \c nullptr if there is none.
  FuncDecl *getCXXSynthesizedOperatorFunc(const ValueDecl *decl);

  ValueDecl *getOriginalForClonedMember(const ValueDecl *decl);
  FuncDecl *getOriginalForVirtualThunk(const FuncDecl *decl);

  void recordForwardingSource(const ValueDecl *decl, ValueDecl *source) {
    forwardingSources[decl] = source;
  }
  /// The declaration \p decl was synthesized around, whether it is a clone of
  /// a base class member, an accessor or operator built on an imported
  /// function, or a thunk around a function template specialization.
  ValueDecl *getForwardingSource(const ValueDecl *decl) {
    if (auto *source = forwardingSources.lookup(decl))
      return source;
    return getOriginalForClonedMember(decl);
  }

  bool isMemberSynthesizedPerType(const ValueDecl *decl);
  void markMemberSynthesizedPerType(const ValueDecl *decl);

  // Cache for already-specialized function templates and any thunks they may
  // have, per Swift declaration of the template: e.g. a member template and its
  // '__<name>Unsafe' migration stub share a C++ specialization, but resolve to
  // different Swift declarations.
  llvm::DenseMap<std::pair<clang::FunctionDecl *, const ValueDecl *>,
                 ValueDecl *>
      specializedFunctionTemplates;

  /// Keeps track of the Clang functions that have been turned into
  /// properties.
  llvm::DenseMap<std::pair<const clang::FunctionDecl *, CArrayProjection>,
                 VarDecl *>
      FunctionsAsProperties;

  /// Maps a foreign reference type's Clang record to the (retain, release)
  /// Clang functions that implement its custom reference counting.
  ///
  /// The entry is populated by \c importer::checkRetainReleaseFunctions when an
  /// FRT is imported, and consumed during IRGen. Three states are possible:
  ///   - no entry: the record is not a (valid) foreign reference type;
  ///   - {nullptr, nullptr}: an immortal FRT, which has no custom retain/release
  ///     operations;
  ///   - {retain, release}: a shared FRT, where both functions are the concrete
  ///     Clang callees that IRGen should emit calls to.
  llvm::DenseMap<const clang::RecordDecl *,
                 std::pair<const clang::FunctionDecl *,
                           const clang::FunctionDecl *>>
      FRTRetainReleaseFunctions;

  /// Records the (retain, release) Clang operations for the foreign reference
  /// type \p classDecl. Passing null functions marks the type as immortal.
  void setForeignReferenceTypeOperations(const clang::RecordDecl *decl,
                                         const clang::FunctionDecl *retain,
                                         const clang::FunctionDecl *release) {
    FRTRetainReleaseFunctions[decl] = {retain, release};
  }

  /// Returns the (retain, release) Clang operations for the foreign reference
  /// type \p decl, or {nullptr, nullptr} if it has no custom reference counting
  /// (i.e. it is immortal or not a valid foreign reference type).
  std::pair<const clang::FunctionDecl *, const clang::FunctionDecl *>
  getForeignReferenceTypeOperations(const clang::RecordDecl *decl) {
    auto it = FRTRetainReleaseFunctions.find(decl);
    if (it == FRTRetainReleaseFunctions.end())
      return {nullptr, nullptr};
    return it->second;
  }

  /// Maps each type that exposes an unusable foreign type to that unusable
  /// type and why.
  ///
  /// An unusable type maps to itself; other entries are added lazily.
  /// FIXME: If a type exposes several unusable types, this only records one.
  ///
  /// Types known not to expose an unusable type are not in this map; they are
  /// marked with \c NominalTypeDecl::setNoExposedUnusableForeignTypes instead.
  llvm::DenseMap<const NominalTypeDecl *, UnusableForeignType>
      UnusableForeignTypes;

  /// If \p type exposes a foreign type that Swift code must not use, returns
  /// that type and the reason. Otherwise, returns an empty result.
  ///
  /// A type T exposes an unusable type U if:
  ///   - T is U; or
  ///   - T is formed from a type that exposes U: a generic argument,
  ///     a tuple element, a function parameter or result (except of a C
  ///     function pointer), or the instance type of a metatype; or
  ///   - T is a struct or enum that Swift copies and destroys field by field,
  ///     and one of its stored properties, enum payloads, or C++ base classes
  ///     exposes U. Exception: if a C++ base class is U itself, T exposes U
  ///     only if U is unusable for a reason that derived classes inherit
  ///     (see \c UnusableForeignType::isInheritedByDerivedClasses).
  ///
  /// The last rule does not apply to:
  ///   - classes, since copying a reference doesn't copy the object;
  ///   - unsafe pointers (e.g. `UnsafePointer<U>`), since they don't copy or
  ///     destroy U;
  ///   - resilient types, since their storage is hidden; and
  ///   - C++ records that C++ copies and destroys, i.e., records with a public
  ///     copy constructor and a non-trivial destructor.
  ///
  /// Skips the types in \p usableTypes, and adds the types found not to expose
  /// an unusable type.
  UnusableForeignType exposesUnusableForeignType(
      CanType type, UsableForeignTypeCache &usableTypes);

  /// Declarations and expressions to check for unusable foreign types, in the
  /// order they were type-checked.
  std::vector<PendingUnusableForeignTypeCheck> PendingUnusableForeignTypeChecks;

  /// (outermost enclosing declaration, unusable foreign type) pairs that have
  /// been diagnosed, so that each declaration gets at most one error per
  /// unusable type.
  llvm::DenseSet<std::pair<const Decl *, const NominalTypeDecl *>>
      DiagnosedUnusableForeignTypes;

  /// Calling AbstractFunctionDecl::getLifetimeDependencies before we added
  /// the conformances we want to all the imported types is problematic because
  /// it will populate the conformance too early. To avoid the need for that we
  /// store functions with interesting lifetimes.
  llvm::DenseSet<const AbstractFunctionDecl *> returnsSelfDependentValue;

  importer::EnumInfo getEnumInfo(const clang::EnumDecl *decl) {
    return getNameImporter().getEnumInfo(decl);
  }
  importer::EnumKind getEnumKind(const clang::EnumDecl *decl) {
    return getNameImporter().getEnumKind(decl);
  }

private:
  llvm::DenseMap<const clang::CXXRecordDecl *,
                 llvm::SmallDenseSet<const clang::CXXMethodDecl *>>
      ambiguousVirtualOverrides;

public:
  bool isAmbiguouslyOverridden(const clang::CXXRecordDecl *Record,
                               const clang::CXXMethodDecl *Method);

private:
  /// A mapping from imported declarations to their "alternate" declarations,
  /// for cases where a single Clang declaration is imported to two
  /// different Swift declarations.
  llvm::DenseMap<Decl *, TinyPtrVector<ValueDecl *>> AlternateDecls;

public:
  /// Keep track of initializer declarations that correspond to
  /// imported methods.
  llvm::DenseMap<
      std::tuple<const clang::ObjCMethodDecl *, const DeclContext *, Version>,
      ConstructorDecl *> Constructors;

  /// Keep track of all initializers that have been imported into a
  /// nominal type.
  llvm::DenseMap<const NominalTypeDecl *, TinyPtrVector<ConstructorDecl *>>
      ConstructorsForNominal;

  /// Keep track of all member declarations that have been imported into
  /// a nominal type.
  llvm::DenseMap<const NominalTypeDecl *,
                 llvm::DenseMap<DeclBaseName,
                                TinyPtrVector<ValueDecl *>>>
      MembersForNominal;

  /// Keep track of the nested 'Code' enum for imported error wrapper
  /// structs.
  llvm::DenseMap<const StructDecl *, EnumDecl *> ErrorCodeEnums;

  /// Retrieve the alternative declaration for the given imported
  /// Swift declaration.
  ArrayRef<ValueDecl *> getAlternateDecls(Decl *decl) {
    auto known = AlternateDecls.find(decl);
    if (known == AlternateDecls.end()) return {};
    return known->second;
  }

  /// Add an alternative decl
  void addAlternateDecl(Decl *forDecl, ValueDecl *altDecl) {
    auto &vec = AlternateDecls[forDecl];
    for (auto alt : vec)
      if (alt == altDecl)
        return;
    vec.push_back(altDecl);
  }

  /// The maximum access level a declaration can have while still being
  /// usable from the given C array projection, given whether it needs a
  /// counterpart in the other projection to be fully available.
  AccessLevel getMaxAccessLevel(CArrayProjection projection, bool needsBoth) {
    if (needsBoth && VisibleCArrayProjection != projection)
      return AccessLevel::Internal;
    return AccessLevel::Open;
  }

private:
  /// NSObject, imported into Swift.
  Type NSObjectTy;

  /// A pair containing a ClangModuleUnit,
  /// and whether the overlays of its re-exported modules have all been forced
  /// to load already.
  using ModuleInitPair = llvm::PointerIntPair<ClangModuleUnit *, 1, bool>;

public:
  /// A map from Clang modules to their Swift wrapper modules.
  llvm::SmallDenseMap<const clang::Module *, ModuleInitPair, 16> ModuleWrappers;

  /// The module unit that contains declarations from imported headers.
  ClangModuleUnit *ImportedHeaderUnit = nullptr;

  /// The modules re-exported by imported headers.
  llvm::SmallVector<clang::Module *, 8> ImportedHeaderExports;

  /// The modules that requested imported headers.
  ///
  /// These are used to look up Swift classes forward-declared with \@class.
  TinyPtrVector<ModuleDecl *> ImportedHeaderOwners;

  /// Clang's objectAtIndexedSubscript: selector.
  clang::Selector objectAtIndexedSubscript;

  /// Clang's setObjectAt:indexedSubscript: selector.
  clang::Selector setObjectAtIndexedSubscript;

  /// Clang's objectForKeyedSubscript: selector.
  clang::Selector objectForKeyedSubscript;

  /// Clang's setObject:forKeyedSubscript: selector.
  clang::Selector setObjectForKeyedSubscript;

private:
  /// Records those modules that we have looked up.
  llvm::DenseMap<Identifier, ModuleDecl *> checkedModules;

  /// The set of imported protocols for a declaration, used only to
  /// load all members of the declaration.
  llvm::DenseMap<const Decl *, ArrayRef<ProtocolDecl *>>
    ImportedProtocols;

  void startedImportingEntity();

public:
  importer::PlatformAvailability platformAvailability;

  /// The synthesized predicate functions for imported `VarDecl`s that represent
  /// availability domains.
  llvm::DenseMap<const clang::VarDecl *, FuncDecl *>
      availabilityDomainPredicates;

private:
  /// For importing names. This is initialized by the ClangImporter::create()
  /// after having set up a suitable Clang instance.
  std::unique_ptr<importer::NameImporter> nameImporter = nullptr;

  /// If there is a single .PCH file imported into the __ObjC module, this
  /// is the filename of that PCH. When other files are imported, this should
  /// be std::nullopt.
  std::optional<std::string> SinglePCHImport = std::nullopt;

public:
  importer::NameImporter &getNameImporter() {
    assert(nameImporter && "haven't finished initialization");
    return *nameImporter;
  }

  /// Tracks top level decls from the bridging header.
  std::vector<clang::Decl *> BridgeHeaderTopLevelDecls;
  std::vector<llvm::PointerUnion<clang::ImportDecl *, ImportDecl *>>
    BridgeHeaderTopLevelImports;

  /// Tracks macro definitions from the bridging header.
  std::vector<clang::IdentifierInfo *> BridgeHeaderMacros;
  /// Tracks included headers from the bridging header.
  llvm::DenseSet<clang::FileEntryRef> BridgeHeaderFiles;

  /// The CASID for PCH file if applicable. Otherwise, it should be std::nullopt.
  std::optional<std::string> CASIDForPCH = std::nullopt;

  void addBridgeHeaderTopLevelDecls(clang::Decl *D);
  static bool shouldIgnoreBridgeHeaderTopLevelDecl(clang::Decl *D);

private:
  /// When set, ClangImporter is disabled, and all requests go to the
  /// DWARFImporter delegate.
  bool DisableSourceImport;
  
  /// File dependency tracker, if installed.
  DependencyTracker *SwiftDependencyTracker = nullptr;

  /// The DWARF importer delegate, if installed.
  DWARFImporterDelegate *DWARFImporter = nullptr;

  /// The list of Clang modules found in the debug info.
  llvm::DenseMap<Identifier, LoadedFile *> DWARFModuleUnits;

  /// Load a module using the clang::CompilerInstance.
  ModuleDecl *loadModuleClang(SourceLoc importLoc,
                              ImportPath::Module path);
  
  /// "Load" a module from debug info. Because debug info types are read on
  /// demand, this doesn't really do any work.
  ModuleDecl *loadModuleDWARF(SourceLoc importLoc,
                              ImportPath::Module path);

  /// Lookup a clang module.
  clang::Module *lookupModule(StringRef moduleName);

public:
  /// Load a module using either method.
  ModuleDecl *loadModule(SourceLoc importLoc,
                         ImportPath::Module path);

  static void recordImplicitUnwrapForDecl(ValueDecl *decl, bool isIUO) {
    if (!isIUO)
      return;

#if !defined(NDEBUG)
    Type ty;
    if (auto *FD = dyn_cast<FuncDecl>(decl)) {
      ty = FD->getResultInterfaceType();
    } else if (auto *CD = dyn_cast<ConstructorDecl>(decl)) {
      ty = CD->getResultInterfaceType();
    } else {
      ty = cast<AbstractStorageDecl>(decl)->getValueInterfaceType();
    }
    assert(ty->getOptionalObjectType());
#endif

    decl->setImplicitlyUnwrappedOptional(true);
  }

  /// Retrieve the Clang AST context.
  clang::ASTContext &getClangASTContext() const {
    return Instance->getASTContext();
  }

  /// Retrieve the Clang Sema object.
  clang::Sema &getClangSema() const {
    return Instance->getSema();
  }

  /// Retrieve the Clang AST context.
  clang::Preprocessor &getClangPreprocessor() const {
    return Instance->getPreprocessor();
  }
  
  clang::CodeGenOptions &getCodeGenOpts() const {
    return Instance->getCodeGenOpts();
  }

  importer::ClangSourceBufferImporter &getBufferImporterForDiagnostics() {
    return BuffersForDiagnostics;
  }

  /// Imports the given header contents into the Clang context.
  bool importHeader(ModuleDecl *adapter, StringRef headerName,
                    SourceLoc diagLoc, bool trackParsedSymbols,
                    std::unique_ptr<llvm::MemoryBuffer> contents,
                    bool implicitImport);

  /// Retrieve the imported module that should contain the given
  /// Clang decl.
  ClangModuleUnit *getClangModuleForDecl(const clang::Decl *D,
                                         bool allowForwardDeclaration = false);

  /// Whether NSUInteger can be imported as Int in certain contexts. If false,
  /// should always be imported as UInt.
  static bool shouldAllowNSUIntegerAsInt(bool isFromSystemModule,
                                         const clang::NamedDecl *decl);

  /// Converts the given Swift identifier for Clang.
  clang::DeclarationName exportName(Identifier name);

  /// Imports the full name of the given Clang declaration into Swift.
  ///
  /// Note that this may result in a name very different from the Clang name,
  /// so it should not be used when referencing Clang symbols.
  ///
  /// \param D The Clang declaration whose name should be imported.
  importer::ImportedName importFullName(const clang::NamedDecl *D,
                                        Version version,
                                        clang::DeclarationName givenName =
                                          clang::DeclarationName()) {
    return getNameImporter().importName(D, version, givenName);
  }

  /// Print an imported name as a string suitable for the swift_name attribute,
  /// or the 'Rename' field of AvailableAttr.
  void printSwiftName(importer::ImportedName name,
                      importer::ImportNameVersion version,
                      bool fullyQualified,
                      llvm::raw_ostream &os);

  /// Emit a diagnostic, taking care not to interrupt a diagnostic that's
  /// already in flight.
  template<typename ...Args>
  void diagnose(Args &&...args) {
    // If we're in the middle of pretty-printing, suppress diagnostics.
    if (SwiftContext.Diags.isPrettyPrintingDecl()) {
      return;
    }

    SwiftContext.Diags.diagnose(std::forward<Args>(args)...);
  }

  /// Emit a diagnostic, taking care not to interrupt a diagnostic that's
  /// already in flight.
  template<typename ...Args>
  void diagnose(SourceLoc loc, Args &&...args) {
    // If we're in the middle of pretty-printing, suppress diagnostics.
    if (SwiftContext.Diags.isPrettyPrintingDecl()) {
      return;
    }

    SwiftContext.Diags.diagnose(loc, std::forward<Args>(args)...);
  }

  /// Emit a diagnostic at a clang source location, falling back to a Swift
  /// location if the clang one is invalid.
  ///
  /// The diagnostic will appear in the header file rather than in a generated
  /// interface. Use this to diagnose issues with declarations that are not
  /// imported or that are not reflected in a generated interface.
  template<typename ...Args>
  InFlightDiagnostic diagnose(HeaderLoc loc, Args &&...args) {
    // If we're in the middle of pretty-printing, suppress diagnostics.
    if (SwiftContext.Diags.isPrettyPrintingDecl()) {
      return InFlightDiagnostic();
    }

    auto swiftLoc = loc.fallbackLoc;
    if (loc.clangLoc.isValid()) {
      auto &clangSrcMgr = loc.sourceMgr ? *loc.sourceMgr
                        : getClangASTContext().getSourceManager();
      auto &bufferImporter = getBufferImporterForDiagnostics();
      swiftLoc = bufferImporter.resolveSourceLocation(clangSrcMgr,
                                                      loc.clangLoc);
    }

    return SwiftContext.Diags.diagnose(swiftLoc, std::forward<Args>(args)...);
  }

  void addImportDiagnostic(
      ImportDiagnosticTarget target, Diagnostic &&diag,
      clang::SourceLocation loc);

  /// Import the given Clang identifier into Swift.
  ///
  /// \param identifier The Clang identifier to map into Swift.
  ///
  /// \param removePrefix The prefix to remove from the Clang name to produce
  /// the Swift name. If the Clang name does not start with this prefix,
  /// nothing is removed.
  Identifier importIdentifier(const clang::IdentifierInfo *identifier,
                              StringRef removePrefix = "") const;

  /// Import an Objective-C selector.
  ObjCSelector importSelector(clang::Selector selector);

  /// Import a Swift name as a Clang selector.
  clang::Selector exportSelector(DeclName name, bool allowSimpleName = true);

  /// Export a Swift Objective-C selector as a Clang Objective-C selector.
  clang::Selector exportSelector(ObjCSelector selector);

  /// Import the given Swift source location into Clang.
  clang::SourceLocation exportSourceLoc(SourceLoc loc);

  /// Import the given Clang source location into Swift.
  SourceLoc importSourceLoc(clang::SourceLocation loc);

  /// Import the given Clang preprocessor macro as a Swift value decl.
  ///
  /// \p macroNode must be a MacroInfo or a ModuleMacro.
  ///
  /// \returns The imported declaration, or null if the macro could not be
  /// translated into Swift.
  ValueDecl *importMacro(Identifier name, ClangNode macroNode,
                         const clang::IdentifierInfo *II = nullptr);

  /// Map a Clang identifier name to its imported Swift equivalent.
  StringRef getSwiftNameFromClangName(StringRef name);

  /// Retrieve the placeholder source file for use in parsing Swift attributes
  /// of the given Decl.
  SourceFile &getClangSwiftAttrSourceFile(Decl *MappedDecl,
                                          StringRef attributeText, bool cached);

  /// Create attribute with given text and attach it to decl, creating or
  /// retrieving a chached source file as needed.
  void importNontrivialAttribute(Decl *MappedDecl, StringRef attributeText);

  /// Import attributes from the given Clang declaration to its Swift
  /// equivalent.
  ///
  /// \param ClangDecl The decl being imported.
  /// \param MappedDecl The decl to attach attributes to.
  /// \param NewContext If present, the Clang node for the context the decl is
  /// being imported into, which may affect info from API notes.
  void importAttributes(const clang::NamedDecl *ClangDecl, Decl *MappedDecl,
                        const clang::ObjCContainerDecl *NewContext = nullptr);

  /// The availability that \p decl needs at a minimum, without considering any
  /// availability attributes on its clang node. In many cases it returns
  ///  \c isAlwaysAvailable() .
  AvailabilityRange getAvailabilityFloor(Decl *decl);

  /// Add an \c @available attribute with the version returned by
  /// \c getAvailabilityFloor(). Use this only for declarations that \em don't
  /// pass through \c importAttributes() .
  void applyAvailabilityFloor(Decl *decl);

  Type applyImportTypeAttrs(ImportTypeAttrs attrs, Type type,
                 llvm::function_ref<void(Diagnostic &&)> addImportDiagnosticFn);

  /// Determines whether the given Clang declaration has conflicting
  /// Swift attributes and emits diagnostics for any violations found.
  ///
  /// \param decl The Clang record or function declaration to validate.
  void validateSwiftAttributes(const clang::NamedDecl *decl);

  /// Diagnose \c SWIFT_NOESCAPE annotations on \p decl and its parameters that
  /// are ignored, including the redundant ones on C++ references and on
  /// member functions, or that contradict other lifetime annotations.
  void diagnoseNoEscapeAnnotations(const clang::NamedDecl *decl);

  /// Determines the key that should be used to store or look up \p ClangDecl
  /// in \c ImportedDecls . This will usually canonicalize the decl, although
  /// there are rare exceptions.
  ImportedDeclsKey getImportedDeclsKey(const clang::NamedDecl *ClangDecl,
                                       Version version,
                                       bool UseCanonicalDecl = true);

  /// If we already imported a given decl, return the corresponding Swift decl.
  /// Otherwise, return nullptr.
  std::optional<Decl *> importDeclCached(const clang::NamedDecl *ClangDecl,
                                         Version version,
                                         bool UseCanonicalDecl = true);

  /// If \p decl needs multiple C array projections, imports it for all of them,
  /// registers them as counterparts, and returns the projection indicated by
  /// \p version . Otherwise, imports \p decl only for the modern projection and
  /// doesn't register it.
  ///
  /// \param importVersion Imports \p decl for the version it's given. It's
  ///        passed a variant of \p version for each projection that should
  ///        be imported, and should return \c nullptr if the requested
  ///        projection of \p decl is unimportable, or if a \c HiddenStorage
  ///        projection was requested for a declaration that doesn't have
  ///        storage.
  ///
  /// \returns The result of importing \p version, or null if that failed.
  template <typename BodyFn>
  auto forEachCArrayProjection(const clang::NamedDecl *decl, Version version,
                               BodyFn &&importVersion) {
    using DeclTy =
        std::remove_pointer_t<std::invoke_result_t<BodyFn &, Version>>;
    return cast_or_null<DeclTy>(forEachCArrayProjectionImpl(
        decl, version, [&](Version v) -> Decl * { return importVersion(v); }));
  }

  /// If \p needsBoth is true, imports a declaration for both the modern and
  /// legacy C array projections, registering them as counterparts of one
  /// another. Otherwise, imports only a modern projection and does not
  /// register it as a C array projection.
  ///
  /// \param importProjection Imports the declaration for the projection it's
  ///        given. It's passed each projection that should be imported, and
  ///        should return \c nullptr if the requested projection is
  ///        unimportable, or if a \c HiddenStorage projection was requested for
  ///        a declaration that doesn't have storage.
  ///
  /// \returns The result of importing \c Modern, or null if that failed.
  template <typename BodyFn>
  auto forEachCArrayProjection(bool needsBoth, BodyFn &&importProjection) {
    return forEachCArrayProjection(
        needsBoth ? CArrayProjection::Legacy : CArrayProjection::Modern,
        std::move(importProjection));
  }

  /// Imports a declaration for both the modern C array projection and
  /// \p neededCounterpartProjection , registering them as counterparts of one
  /// another. (If \p neededCounterpartProjection is \c Modern, only one
  /// projection is imported and it is not registered.)
  ///
  /// \param importProjection Imports the declaration for the projection it's
  ///        given. It's passed each projection that should be imported, and
  ///        should return \c nullptr if the requested projection is
  ///        unimportable, or if a \c HiddenStorage projection was requested for
  ///        a declaration that doesn't have storage.
  ///
  /// \returns The result of importing \c Modern, or null if that failed.
  template <typename BodyFn>
  auto forEachCArrayProjection(CArrayProjection neededCounterpartProjection,
                               BodyFn &&importProjection) {
    using DeclTy =
        std::remove_pointer_t<std::invoke_result_t<BodyFn &, CArrayProjection>>;
    return cast_or_null<DeclTy>(forEachCArrayProjectionImpl(
        neededCounterpartProjection,
        [&](CArrayProjection p) -> Decl * { return importProjection(p); }));
  }

private:
  Decl *forEachCArrayProjectionImpl(
    const clang::NamedDecl *decl, Version version,
    llvm::function_ref<Decl *(Version)> importVersion);

  Decl *forEachCArrayProjectionImpl(
      CArrayProjection neededProjection,
      llvm::function_ref<Decl *(CArrayProjection)> importProjection);

public:
  Decl *importDeclImpl(const clang::NamedDecl *ClangDecl, Version version,
                       bool &TypedefIsSuperfluous, bool &HadForwardDeclaration);

  Decl *importDeclAndCacheImpl(const clang::NamedDecl *ClangDecl,
                               Version version,
                               bool SuperfluousTypedefsAreTransparent,
                               bool UseCanonicalDecl);

  /// Same as \c importDeclReal, but for use inside importer
  /// implementation.
  ///
  /// Unlike \c importDeclReal, this function for convenience transparently
  /// looks through superfluous typedefs and returns the imported underlying
  /// decl in that case.
  Decl *importDecl(const clang::NamedDecl *ClangDecl, Version version,
                   bool UseCanonicalDecl = true) {
    return importDeclAndCacheImpl(ClangDecl, version,
                                  /*SuperfluousTypedefsAreTransparent=*/true,
                                  /*UseCanonicalDecl*/ UseCanonicalDecl);
  }

  Decl *lookupImportedDecl(const clang::NamedDecl *decl) {
    auto Known = importDeclCached(decl, CurrentVersion, true);
    if (Known.has_value())
      return Known.value();
    return nullptr;
  }

  /// Import the given Clang declaration into Swift.  Use this function
  /// outside of the importer implementation, when importing a decl requested by
  /// Swift code.
  ///
  /// \returns The imported declaration, or null if this declaration could
  /// not be represented in Swift.
  Decl *importDeclReal(const clang::NamedDecl *ClangDecl, Version version,
                       bool useCanonicalDecl = true) {
    return importDeclAndCacheImpl(ClangDecl, version,
                                  /*SuperfluousTypedefsAreTransparent=*/false,
                                  /*UseCanonicalDecl*/ useCanonicalDecl);
  }

  /// Import a cloned version of the given declaration, which is part of
  /// an Objective-C protocol and currently must be a method or property, into
  /// the given declaration context.
  ///
  /// \returns The imported declaration, or null if this declaration could not
  /// be represented in Swift.
  Decl *importMirroredDecl(const clang::NamedDecl *decl, DeclContext *dc,
                           Version version, ProtocolDecl *proto);

  void importInheritedConstructors(const clang::ObjCInterfaceDecl *curObjCClass,
                                   const ClassDecl *classDecl,
                                   SmallVectorImpl<Decl *> &newMembers);
  void importMirroredProtocolMembers(const clang::ObjCContainerDecl *decl,
                                     DeclContext *dc,
                                     std::optional<DeclBaseName> name,
                                     SmallVectorImpl<Decl *> &members);

  /// Utility function for building simple generic signatures.
  GenericSignature buildGenericSignature(GenericParamList *genericParams,
                                          DeclContext *dc);

  /// Import the given Clang declaration context into Swift.
  ///
  /// Usually one will use \c importDeclContextOf instead.
  ///
  /// \returns The imported declaration context, or null if it could not
  /// be converted.
  DeclContext *importDeclContextImpl(const clang::Decl *ImportingDecl,
                                     const clang::DeclContext *dc);

private:
  /// Declarations currently being imported by \c importDeclForDeclContext().
  /// Used to break cycles when a swift_name attribute is circular in a way that
  /// can't be resolved, or there is some other cycle through
  /// \c importDeclContextOf().
  llvm::SmallVector<std::tuple<const clang::Decl *, StringRef,
                               const clang::NamedDecl *, Version, bool>, 8>
      contextDeclsBeingImported;

  /// Records which contexts \c importDeclForDeclContext() has already warned
  /// were unimportable.
  llvm::SmallPtrSet<const clang::NamedDecl *, 4> contextDeclsWarnedAbout;

  /// Exactly equivalent to \c importDecl(), except with additional
  /// cycle-breaking code.
  ///
  /// \param writtenName The name that should be used for the declaration
  ///        in cycle diagnostics.
  Decl *importDeclForDeclContext(const clang::Decl *ImportingDecl,
                                 StringRef writtenName,
                                 const clang::NamedDecl *ClangDecl,
                                 Version version,
                                 bool UseCanonicalDecl = true);

  /// Recursion depth of importDecl[Real] calls.
  int64_t importDeclRecursionDepth = 0;

public:
  /// Import the declaration context of a given Clang declaration into
  /// Swift.
  ///
  /// \param context The effective context as determined by importFullName.
  ///
  /// \returns The imported declaration context, or null if it could not
  /// be converted.
  DeclContext *importDeclContextOf(const clang::Decl *D,
                                   EffectiveClangContext context,
                                   bool allowForwardDeclaration = false);

  /// Determine whether the given declaration is considered
  /// 'unavailable' in Swift.
  bool isUnavailableInSwift(const clang::Decl *decl) {
    return importer::isUnavailableInSwift(
        decl, &platformAvailability, SwiftContext.LangOpts.EnableObjCInterop);
  }

  /// Add "Unavailable" annotation to the swift declaration.
  void markUnavailable(ValueDecl *decl, StringRef unavailabilityMsg);

  /// Add an implicit \c @unsafe attribute to \p decl.
  /// An existing \c @unsafe attribute is upgraded to \c @unsafe(always) when
  /// needed.
  void markUnsafe(ValueDecl *decl, bool always);

  /// Whether \p method looks like a projection out of 'self' that Swift cannot
  /// check, and is therefore unsafe. This is the '__<name>Unsafe' rename
  /// heuristic, except that a method returning a non-escapable value is left
  /// to the lifetime analysis: Swift checks the dependencies of its result.
  ///
  /// Returns the heuristic's reason, so a diagnostic can explain it, or nothing
  /// when the method is not an unchecked projection.
  std::optional<importer::CxxUnsafetyReason>
  isUncheckedCxxProjection(const clang::CXXMethodDecl *method);

  /// Create a decl with error type and an "unavailable" attribute on it
  /// with the specified message.
  ValueDecl *createUnavailableDecl(Identifier name, DeclContext *dc, Type type,
                                   StringRef UnavailableMessage, bool isStatic,
                                   ClangNode ClangN, AccessLevel access);

  /// Add a synthesized typealias to the given nominal type.
  static void addSynthesizedTypealias(NominalTypeDecl *nominal, Identifier name,
                                      Type underlyingType);

  void addSynthesizedProtocolAttrs(
      NominalTypeDecl *nominal,
      ArrayRef<KnownProtocolKind> synthesizedProtocolAttrs,
      bool isUnchecked = false,
      bool isSuppressed = false);

  static void makeComputed(AbstractStorageDecl *storage, AccessorDecl *getter,
                           AccessorDecl *setter);

  /// Retrieve the standard library module.
  ModuleDecl *getStdlibModule();

  /// Retrieve the named module.
  ///
  /// \param name The name of the module.
  ///
  /// \returns The named module, or null if the module has not been imported.
  ModuleDecl *getNamedModule(StringRef name);

  ImportPath::Builder getSwiftModulePath(const clang::Module *M) const;

  /// Returns the "Foundation" module, if it can be loaded.
  ///
  /// After this has been called, the Foundation module will or won't be loaded
  /// into the ASTContext.
  ModuleDecl *tryLoadFoundationModule();

  /// Returns whether or not the "Foundation" module can be imported, without loading it.
  bool canImportFoundationModule();

  /// Retrieves the Swift wrapper for the given Clang module, creating
  /// it if necessary.
  ClangModuleUnit *getWrapperForModule(const clang::Module *underlying,
                                       SourceLoc importLoc = SourceLoc());

  /// Constructs a Swift module for the given Clang module.
  ModuleDecl *finishLoadingClangModule(const clang::Module *clangModule,
                                       SourceLoc importLoc);

  /// Call finishLoadingClangModule on each deferred import collected
  /// while scanning a bridging header or PCH.
  void handleDeferredImports(SourceLoc diagLoc);

  /// Retrieve the named Swift type, e.g., Int32.
  ///
  /// \param moduleName The name of the module in which the type should occur.
  ///
  /// \param name The name of the type to find.
  ///
  /// \returns The named type, or null if the type could not be found.
  Type getNamedSwiftType(StringRef moduleName, StringRef name);

  /// Retrieve the named Swift type, e.g., Int32.
  ///
  /// \param module The module in which the type should occur.
  ///
  /// \param name The name of the type to find.
  ///
  /// \returns The named type, or null if the type could not be found.
  Type getNamedSwiftType(ModuleDecl *module, StringRef name);

  /// Retrieve the NSObject type.
  Type getNSObjectType();

  /// Retrieve the NSObject protocol type.
  Type getNSObjectProtocolType();

  /// Determines whether the given type matches an implicit type
  /// bound of "Hashable", which is used to validate NSDictionary/NSSet.
  bool matchesHashableBound(Type type);

  /// Determines whether the type declared by the given declaration
  /// is over-aligned.
  bool isOverAligned(const clang::TypeDecl *typeDecl) const;
  bool isOverAligned(clang::QualType type) const;

  /// Determines whether the given Clang type is serializable in a
  /// Swift AST.  This should only be called after successfully importing
  /// the type, because it will look for a stable serialization path for any
  /// referenced declarations, which may depend on whether there's a known
  /// import of it.  (It will not try to import the declaration to avoid
  /// circularity problems.)
  ///
  /// Note that this will only check the requested sugaring of the given
  /// type (depending on \c checkCanonical); the canonical type may be
  /// serializable even if the non-canonical type is not, or vice-versa.
  ClangModuleLoader::SerializableInfo isSerializable(clang::QualType type,
                                                     bool checkCanonical);

  /// Try to find a stable Swift serialization path for the given Clang
  /// declaration.
  StableSerializationPath findStableSerializationPath(const clang::Decl *decl);

  /// Look up and attempt to import a Clang declaration with
  /// the given name.
  Decl *importDeclByName(StringRef name);

  /// Import the given Clang type into Swift.
  ///
  /// \param type The Clang type to import.
  ///
  /// \param kind A classification of the immediate context in which this type
  ///   will be used. Different contexts result in the type being imported
  ///   differently; for example, CF types are normally considered Unmanaged,
  ///   but in parameter position they are known to always be passed at +0.
  ///   See also the \p topLevelBridgeability parameter.
  ///
  /// \param addImportDiagnosticFn A function that can be called to add import
  ///   diagnostics to the declaration being imported. This can be any lambda or
  ///   callable object, but it's designed to be compatible with
  ///   \c ImportDiagnosticAdder .
  ///
  /// \param allowNSUIntegerAsInt If true, NSUInteger will be imported as Int
  ///   in certain contexts. If false, it will always be imported as UInt.
  ///
  /// \param topLevelBridgeability A classification of the top-level context in
  ///   which this type will be used. This and \p kind are used together to
  ///   determine whether a type can be imported in a more Swifty way than
  ///   a naive translation of its C type. Full bridgeability requires that SIL
  ///   can get back to the original Clang type if it needs to, which implies
  ///   that this type is part of a top-level declaration where we do bridging.
  ///   Without full bridgeability, we can still do some Swifty importing (e.g.
  ///   mapping NSString to String) if we're in an immediate context \p kind
  ///   that allows bridging, but only in cases where Swift's default mapping
  ///   "back" to C is the correct one. If the original type has something
  ///   funny going on, we either have to use a less lossy version of the type
  ///   (ObjCBool rather than Bool) or refuse to import it at all (a block with
  ///   the \c ns_returns_retained attribute).
  ///
  /// \param attrs Attributes extracted from the declaration containing the type
  ///   that should be applied to it. This should usually generated by applying
  ///   \c getImportTypeAttrs() to the declaration.
  ///
  /// \param optional If the imported type was a pointer-like type in C, this
  ///   optionality is applied to the resulting Swift type.
  ///
  /// \param resugarNSErrorPointer If true, Objective-C's `NSError **` is
  ///   imported as Foundation.NSErrorPointer rather than
  ///   AutoreleasingUnsafeMutablePointer<...>. This is usually desirable
  ///   behavior, but isn't necessary when we use Swift's \c throws anyway.
  ///   Strictly speaking, though, this is a hack used to break cyclic
  ///   dependencies.
  ///
  /// \returns An ImportedType value which holds the imported type. If
  ///          this type is an Optional, it also has a flag which
  ///          indicates if the Optional is implicitly unwrapped. If
  ///          the type cannot be represented in Swift, then the type
  ///          field will be null.
  ImportedType importType(
      clang::QualType type, ImportTypeKind kind,
      llvm::function_ref<void(Diagnostic &&)> addImportDiagnosticFn,
      bool allowNSUIntegerAsInt, Bridgeability topLevelBridgeability,
      ImportTypeAttrs attrs,
      OptionalTypeKind optional = OTK_ImplicitlyUnwrappedOptional,
      bool resugarNSErrorPointer = true,
      std::optional<unsigned> completionHandlerErrorParamIndex = std::nullopt);

  /// Import the given Clang type into Swift.
  ///
  /// For a description of parameters, see importType(). This differs
  /// only in that it returns a Type rather than ImportedType, which
  /// means that we do not retain the information of whether the type
  /// returned might be an implicitly unwrapped optional.
  ///
  /// \returns The imported type, or null if this type could not be
  ///   represented in Swift.
  Type importTypeIgnoreIUO(
      clang::QualType type, ImportTypeKind kind,
      llvm::function_ref<void(Diagnostic &&)> addImportDiagnosticFn,
      bool allowNSUIntegerAsInt, Bridgeability topLevelBridgeability,
      ImportTypeAttrs attrs,
      OptionalTypeKind optional = OTK_ImplicitlyUnwrappedOptional,
      bool resugarNSErrorPointer = true);

  /// Import the given Clang type into Swift, returning the
  /// Swift parameters and result type and whether we should treat it
  /// as an optional that is implicitly unwrapped.
  ///
  /// The parameters are returned via \c parameterList, and the result type is
  /// the return type of this method.
  ///
  /// \returns A pair of the imported result type and whether we should treat
  /// it as an optional that is implicitly unwrapped. The returned
  /// type is null if it cannot be represented in Swift.

  /// Import the given function type.
  ///
  /// This routine should be preferred when importing function types for
  /// which we have actual function parameters, e.g., when dealing with a
  /// function declaration, because it produces a function type whose input
  /// tuple has argument names.
  ///
  /// \param dc The context the function is being imported into.
  /// \param clangDecl The underlying declaration, if any; should only be
  ///   considered for any attributes it might carry.
  /// \param params The parameter types to the function.
  /// \param isVariadic Whether the function is variadic.
  /// \param isFromSystemModule Whether to apply special rules that only apply
  ///   to system APIs.
  /// \param name The name of the function.
  /// \param[out] parameterList The parameters visible inside the function body.
  ImportedType importFunctionParamsAndReturnType(
      DeclContext *dc, const clang::FunctionDecl *clangDecl,
      ArrayRef<const clang::ParmVarDecl *> params, bool isVariadic,
      bool isFromSystemModule, DeclName name, ParameterList *&parameterList,
      ArrayRef<GenericTypeParamDecl *> genericParams);

  /// Import the given function return type.
  ///
  /// \param dc The context the function is being imported into.
  /// \param clangDecl The underlying declaration, if any; should only be
  ///   considered for any attributes it might carry.
  /// \param allowNSUIntegerAsInt If true, NSUInteger will be imported as Int
  ///        in certain contexts. If false, it will always be imported as UInt.
  ///
  /// \returns the imported function return type, or null if the type cannot be
  /// imported.
  ImportedType importFunctionReturnType(DeclContext *dc,
                                        const clang::FunctionDecl *clangDecl,
                                        bool allowNSUIntegerAsInt);

  /// Computes the imported Swift type of the Clang `VarDecl` \p clangDecl,
  /// without a corresponding Swift `VarDecl`.
  ///
  /// \param clangDecl The Clang `VarDecl` to import the type of.
  /// \param inSystemModule Whether \p clangDecl is from a system module.
  ///
  /// \returns The imported Swift type, or a null `ImportedType` on failure.
  ImportedType importClangVarType(const clang::VarDecl *clangDecl,
                                  bool inSystemModule);

  /// Import the parameter list for a function
  ///
  /// \param clangDecl The underlying declaration, if any; should only be
  ///   considered for any attributes it might carry.
  /// \param params The parameter types to the function.
  /// \param isVariadic Whether the function is variadic.
  /// \param allowNSUIntegerAsInt If true, NSUInteger will be imported as Int
  ///        in certain contexts. If false, it will always be imported as UInt.
  /// \param argNames The argument names
  ///
  /// \returns The imported parameter list on success, or null on failure
  ParameterList *importFunctionParameterList(
      DeclContext *dc, const clang::FunctionDecl *clangDecl,
      ArrayRef<const clang::ParmVarDecl *> params, bool isVariadic,
      bool allowNSUIntegerAsInt, ArrayRef<Identifier> argNames,
      ArrayRef<GenericTypeParamDecl *> genericParams, Type resultType);

  struct ImportParameterTypeResult {
    /// The imported parameter Swift type.
    swift::Type swiftTy;
    /// If the parameter is or not inout.
    bool isInOut;
    /// If the parameter should be imported as consuming.
    bool isConsuming;
    /// If the parameter is implicitly unwrapped or not.
    bool isParamTypeImplicitlyUnwrapped;
  };

  /// Import a parameter type
  ///
  /// \param dc The declaration context in which this parameter appears.
  /// \param parent The declaration with which this parameter is associated.
  /// \param param The underlaying parameter declaraction.
  /// \param optionalityOfParam The kind of optionality for the parameter
  ///        being imported.
  /// \param allowNSUIntegerAsInt If true, NSUInteger will be import as Int
  ///        in certain contexts. If false, it will always be import as UInt.
  /// \param isNSDictionarySubscriptGetter If true, the parameter is being
  ///        imported as part of an NSDictionary subscript getter. If false,
  ///        the parameter belongs to some other kind of method/function.
  /// \param paramIsError If true, the parameter being imported is an NSError
  ///        parameter. If false, the parameter is not an error parameter.
  /// \param paramIsCompletionHandler If true, the parameter being imported is
  ///        a completion handler. If false, the parameter is not a completion
  ///        handler.
  /// \param completionHandlerErrorParamIndex If it contains a value, the value
  ///        indicates the index of the completion handler whose error
  ///        parameter is used to indicate throwing. If None, the function does
  ///        not have such parameter.
  /// \param genericParams For C++ functions, an array of the generic type
  ///        parameters of the function. For the rest of cases, an empty array
  ///        can be provided.
  /// \param addImportDiagnosticFn A function that can be called to add import
  ///        diagnostics to the declaration being imported. This can be any
  ///        lambda or callable object, but it's designed to be compatible
  ///        with \c ImportDiagnosticAdder .
  ///
  /// \returns The imported parameter result on success, or None on failure.
  std::optional<ImportParameterTypeResult> importParameterType(
      DeclContext *dc, const clang::Decl *parent,
      const clang::ParmVarDecl *param, OptionalTypeKind optionalityOfParam,
      bool allowNSUIntegerAsInt, bool isNSDictionarySubscriptGetter,
      bool paramIsError, bool paramIsCompletionHandler,
      std::optional<unsigned> completionHandlerErrorParamIndex,
      ArrayRef<GenericTypeParamDecl *> genericParams,
      llvm::function_ref<void(Diagnostic &&)> addImportDiagnosticFn);

  ImportedType importPropertyType(const clang::ObjCPropertyDecl *clangDecl,
                                  bool isFromSystemModule);

  /// Determines what the type of an effectful, computed read-only property
  /// would be, if the given method were imported as such a property.
  ImportedType importEffectfulPropertyType(const clang::ObjCMethodDecl *decl,
                                            DeclContext *dc,
                                            importer::ImportedName name,
                                            bool isFromSystemModule);

  /// Attempt to infer a default argument for a parameter with the
  /// given Clang \c type, \c baseName, and optionality.
  static ArgumentAttrs
  inferDefaultArgument(clang::QualType type, OptionalTypeKind clangOptionality,
                       DeclBaseName baseName, StringRef argumentLabel,
                       bool isFirstParameter, bool isLastParameter,
                       importer::NameImporter &nameImporter);

  /// Import the parameter and return types of an Objective-C method.
  ///
  /// The parameters are returned via \c bodyParams, and the result type is
  /// the return type of this method.
  ///
  /// Note that this is not appropriate to use for property accessor methods.
  /// Use #importAccessorParamsAndReturnType instead.
  ///
  /// \param dc The context the method is being imported into.
  /// \param clangDecl The underlying declaration.
  /// \param params The parameter types to the function. Note that this may not
  ///   include all parameters defined on the ObjCMethodDecl.
  /// \param isVariadic Whether the function is variadic.
  /// \param isFromSystemModule Whether to apply special rules that only apply
  ///   to system APIs.
  /// \param[out] bodyParams The patterns visible inside the function body.
  /// \param importedName How to import the name of the method.
  /// \param[out] errorConv Whether and how the method throws NSErrors.
  /// \param kind Controls whether we're building a type for a method that
  ///   needs special handling.
  ///
  /// \returns the imported result type, or null if the type cannot be
  /// imported.
  ImportedType importMethodParamsAndReturnType(
      const DeclContext *dc, const clang::ObjCMethodDecl *clangDecl,
      ArrayRef<const clang::ParmVarDecl *> params, bool isVariadic,
      bool isFromSystemModule, ParameterList **bodyParams,
      importer::ImportedName importedName,
      std::optional<ForeignAsyncConvention> &asyncConv,
      std::optional<ForeignErrorConvention> &errorConv, SpecialMethodKind kind);

  /// Import the type of an Objective-C method that will be imported as an
  /// accessor for \p property.
  ///
  /// The parameters are returned via \c bodyParams, and the result type is
  /// the return type of this method.
  ///
  /// \param dc The context the method is being imported into.
  /// \param property The property the method will be an accessor for.
  /// \param clangDecl The underlying declaration.
  /// \param isFromSystemModule Whether to apply special rules that only apply
  ///   to system APIs.
  /// \param importedName How to import the name of the method. This is still
  ///   important to satisfy the AST verifier, even though the method is an
  ///   accessor.
  /// \param[out] params The patterns visible inside the function body.
  ///
  /// \returns the imported result type, or null if the type cannot be
  /// imported.
  ImportedType
  importAccessorParamsAndReturnType(const DeclContext *dc,
                                    const clang::ObjCPropertyDecl *property,
                                    const clang::ObjCMethodDecl *clangDecl,
                                    bool isFromSystemModule,
                                    importer::ImportedName importedName,
                                    ParameterList **params);

  /// Determine whether the given typedef-name is "special", meaning
  /// that it has performed some non-trivial mapping of its underlying type
  /// based on the name of the typedef.
  std::optional<MappedTypeNameKind>
  getSpecialTypedefKind(clang::TypedefNameDecl *decl);

  /// Look up a name, accepting only typedef results.
  const clang::TypedefNameDecl *lookupTypedef(clang::DeclarationName);

  /// Return whether a global of the given type should be imported as a
  /// 'let' declaration as opposed to 'var'.
  static bool shouldImportGlobalAsLet(clang::QualType type);

  /// Record the set of imported protocols for the given declaration,
  /// to be used by member loading.
  ///
  /// FIXME: This is all a hack; we should have lazier deserialization
  /// of protocols separate from their conformances.
  void recordImportedProtocols(Decl *decl,
                               ArrayRef<ProtocolDecl *> protocols) {
    // Nothing to do for protocols.
    if (isa<ProtocolDecl>(decl)) return;

    if (protocols.empty())
      return;

    ImportedProtocols[decl] = SwiftContext.AllocateCopy(protocols);

    if (auto nominal = dyn_cast<NominalTypeDecl>(decl)) {
      nominal->setConformanceLoader(this, 0);
    } else {
      auto ext = cast<ExtensionDecl>(decl);
      ext->setConformanceLoader(this, 0);
    }
  }

  /// Retrieve the imported protocols for the given declaration.
  ArrayRef<ProtocolDecl *> getImportedProtocols(const Decl *decl) {
    auto known = ImportedProtocols.find(decl);
    if (known != ImportedProtocols.end())
      return known->second;
    return ArrayRef<ProtocolDecl *>();
  }

  EnumDecl *lookupErrorCodeEnum(const StructDecl *errorWrapper) {
    auto found = ErrorCodeEnums.find(errorWrapper);
    if (found == ErrorCodeEnums.end())
      return nullptr;
    return found->second;
  }

  virtual void loadStorageMembers(Decl *D, uint64_t unused) override;
  virtual void loadNonStorageMembers(Decl *D, uint64_t unused) override;

  virtual TinyPtrVector<ValueDecl *>
  loadNamedMembers(const IterableDeclContext *IDC, DeclBaseName N,
                   uint64_t contextData) override;

  void insertMembersAndAlternates(const clang::NamedDecl *nd,
                                  SmallVectorImpl<Decl *> &members,
                                  DeclContext *expectedDC = nullptr);

private:
  void
  loadAllMembersOfObjcContainer(Decl *D,
                                const clang::ObjCContainerDecl *objcContainer);
  void collectMembersToAdd(const clang::ObjCContainerDecl *objcContainer,
                           Decl *D, DeclContext *DC,
                           SmallVectorImpl<Decl *> &members);
  void loadAllMembersIntoExtension(ExtensionDecl *ext, uint64_t extra);

  /// Imports \p decl under \p nameVersion with the name \p newName, and adds
  /// it and its alternates to \p ext.
  ///
  /// \returns true if \p decl was successfully imported, whether or not it was
  /// ultimately added to \p ext. This matches the behavior of
  /// forEachDistinctName's callback.
  bool addMemberAndAlternatesToExtension(
      clang::NamedDecl *decl, importer::ImportedName newName,
      importer::ImportNameVersion nameVersion, ExtensionDecl *ext);

public:
  void
  loadAllConformances(
    const Decl *D, uint64_t contextData,
    SmallVectorImpl<ProtocolConformance *> &Conformances) override;

  void finishNormalConformance(NormalProtocolConformance *conformance,
                               uint64_t unused) override;
  
  /// Returns the default definition type for \p ATD.
  Type loadAssociatedTypeDefault(const AssociatedTypeDecl *ATD,
                                 uint64_t contextData) override {
    llvm_unreachable("unimplemented for ClangImporter");
  }

  ValueDecl *
  loadDynamicallyReplacedFunctionDecl(const DynamicReplacementAttr *DRA,
                                      uint64_t contextData) override {
    llvm_unreachable("unimplemented for ClangImporter");
  }

  AbstractFunctionDecl *
  loadReferencedFunctionDecl(const DerivativeAttr *DA,
                             uint64_t contextData) override {
    llvm_unreachable("unimplemented for ClangImporter");
  }

  Type loadTypeEraserType(const TypeEraserAttr *TRA,
                          uint64_t contextData) override {
    llvm_unreachable("unimplemented for ClangImporter");
  }

  VarDecl *loadTailAllocatedCountsDecl(const TailAllocatedAttr *attr,
                                       uint64_t contextData) override {
    llvm_unreachable("unimplemented for ClangImporter");
  }

  ValueDecl *loadTargetFunctionDecl(const AbstractSpecializeAttr *attr,
                                    uint64_t contextData) override {
    llvm_unreachable("unimplemented for ClangImporter");
  }

  void loadRequirementSignature(const ProtocolDecl *decl, uint64_t contextData,
                                SmallVectorImpl<Requirement> &reqs,
                                SmallVectorImpl<ProtocolTypeAlias> &typeAliases) override {
    llvm_unreachable("unimplemented for ClangImporter");
  }

  void loadAssociatedTypes(
      const ProtocolDecl *decl, uint64_t contextData,
      SmallVectorImpl<AssociatedTypeDecl *> &assocTypes) override {
    llvm_unreachable("unimplemented for ClangImporter");
  }

  void loadPrimaryAssociatedTypes(
      const ProtocolDecl *decl, uint64_t contextData,
      SmallVectorImpl<AssociatedTypeDecl *> &assocTypes) override {
    llvm_unreachable("unimplemented for ClangImporter");
  }

  void finishOpaqueTypeDecl(OpaqueTypeDecl *decl,
                            uint64_t contextData) override {
    llvm_unreachable("unimplemented for ClangImporter");
  }

  template <typename DeclTy, typename ...Targs>
  DeclTy *createDeclWithClangNode(ClangNode ClangN, AccessLevel access,
                                  Targs &&... Args) {
    assert(ClangN);
    void *DeclPtr = allocateMemoryForDecl<DeclTy>(SwiftContext, sizeof(DeclTy),
                                                  true);
    auto D = ::new (DeclPtr) DeclTy(std::forward<Targs>(Args)...);
    D->setClangNode(ClangN);
    D->setAccess(access);
    if (auto ASD = dyn_cast<AbstractStorageDecl>(D))
      ASD->setSetterAccess(access);

    if constexpr (std::is_base_of_v<NominalTypeDecl, DeclTy>) {
      // Estimate brace locations.
      clang::SourceLocation begin;
      clang::SourceLocation end;
      if (auto *td = dyn_cast_or_null<clang::TagDecl>(ClangN.getAsDecl())) {
        begin = td->getBraceRange().getBegin();
        end = td->getBraceRange().getEnd();
      } else {
        begin = ClangN.getAsDecl()->getBeginLoc();
        end = ClangN.getAsDecl()->getEndLoc();
      }
      SourceRange range;
      if (begin.isValid() && end.isValid() && D->getNameLoc().isValid())
        range = SourceRange(importSourceLoc(begin), importSourceLoc(end));
      else {
        range = SourceRange(D->getNameLoc(), D->getNameLoc());
      }
      assert(range.isValid() == D->getNameLoc().isValid());
      D->setBraces(range);
#ifndef NDEBUG
      auto declRange = D->getSourceRange();
      CharSourceRange checkValidRange(SwiftContext.SourceMgr, declRange.Start,
                                      declRange.End);
#endif
    }

    // SwiftAttrs on ParamDecls are interpreted by applyParamAttributes().
    if (!isa<ParamDecl>(D))
      importSwiftAttrAttributes(D);

    return D;
  }

  void importSwiftAttrAttributes(Decl *decl);

  /// Add the explicit protocol conformance specified by the given swift_attr
  /// attribute to the given nominal type.
  void addExplicitProtocolConformance(
      NominalTypeDecl *decl,
      clang::SwiftAttrAttr *conformsToAttr,
      llvm::SmallSet<ProtocolDecl *, 4> &alreadyAdded);

  /// Add explicit protocol conformances from the bases of the given C++ class
  /// declaration's swift_attr attributes to the given nominal type.
  void addExplicitProtocolConformancesFromBases(
      NominalTypeDecl *nominal,
      const clang::CXXRecordDecl *cxxRecordDecl,
      bool isBase);

  /// Add implicit typealiases required when turning the given nominal type
  /// into an option set.
  void addOptionSetTypealiases(NominalTypeDecl *nominal) const;

  void swiftify(AbstractFunctionDecl *MappedDecl);

  /// Tracks whether we have already warned the user that the loaded
  /// _SwiftifyImport macro plugin lacks the `nullableAsEmptySpan`
  /// parameter required by the `SafeInteropWrappersNullAsEmptySpan` feature.
  /// Used to avoid emitting the same warning once per imported function.
  bool DiagnosedMissingNullableAsEmptySpanParam = false;

  void attachSafeFFImplPeerMacro(AbstractFunctionDecl *safeSwiftDecl,
                                 DeclName introducedPeerName);

  /// Create the internal _AddSafeFFImplPeer macro declaration for a single
  /// attachment, whose peer introduces a peer with \p introducedName.
  MacroDecl *createSafeFFImplMacroDecl(DeclName introducedName);

  /// Find the lookup table that corresponds to the given Clang module.
  ///
  /// \param clangModule The module, or null to indicate that we're talking
  /// about the directly-parsed headers.
  SwiftLookupTable *findLookupTable(const clang::Module *clangModule);

  /// Find the lookup table that should contain the given Clang declaration.
  SwiftLookupTable *findLookupTable(const clang::Decl *decl);

  /// Register a Clang declaration synthesized by the importer so that it is
  /// discoverable by Swift name lookup and resolvable when a cross-reference
  /// to it is deserialized. Marks it always-visible and adds it to the lookup
  /// table(s) for \p anchorDecl (and its owning module, to handle
  /// namespace-spanning C++ declarations).
  void registerSynthesizedClangDecl(clang::FunctionDecl *synthesizedDecl,
                                    const clang::Decl *anchorDecl);

  /// Visit each of the lookup tables in some deterministic order.
  ///
  /// \param fn Invoke the given visitor for each table. If the
  /// visitor returns true, stop early.
  ///
  /// \returns \c true if the \c visitor ever returns \c true, \c
  /// false otherwise.
  bool forEachLookupTable(llvm::function_ref<bool(SwiftLookupTable &table)> fn);

  /// Determine whether the given Clang entry is visible.
  ///
  /// FIXME: this is an elaborate hack to badly reflect Clang's
  /// submodule visibility into Swift.
  bool isVisibleClangEntry(const clang::NamedDecl *clangDecl) const;
  bool isVisibleClangEntry(SwiftLookupTable::SingleEntry entry) const;

  /// Look for namespace-scope values with the given name in the given
  /// Swift lookup table.
  bool lookupValue(SwiftLookupTable &table, DeclName name,
                   VisibleDeclConsumer &consumer);

  /// Look for namespace-scope values with the given name using the
  /// DWARFImporterDelegate.
  /// \param inModule only return results from this module.
  void lookupValueDWARF(DeclName name, NLKind lookupKind, Identifier inModule,
                        SmallVectorImpl<ValueDecl *> &results);

  /// Look for top-level scope types with a name and kind using the
  /// DWARFImporterDelegate.
  void lookupTypeDeclDWARF(StringRef rawName, ClangTypeKind kind,
                           llvm::function_ref<void(TypeDecl *)> receiver);

  /// Look for namespace-scope values in the given Swift lookup table.
  void lookupVisibleDecls(SwiftLookupTable &table,
                          VisibleDeclConsumer &consumer);

  /// Look for Objective-C members with the given name in the given
  /// Swift lookup table.
  void lookupObjCMembers(SwiftLookupTable &table, DeclName name,
                         VisibleDeclConsumer &consumer);

  /// Look for all Objective-C members in the given Swift lookup table.
  void lookupAllObjCMembers(SwiftLookupTable &table,
                            VisibleDeclConsumer &consumer);

  /// Emits diagnostics for any declarations named name
  /// whose direct declaration context is a TU.
  void diagnoseTopLevelValue(const DeclName &name);

  /// Emit diagnostics for declarations named name that are members
  /// of the provided container.
  void diagnoseMemberValue(const DeclName &name,
                           const clang::DeclContext *container);

  /// Emit any import diagnostics associated with the given Clang node.
  ///
  /// \param visited Declarations already traversed for the current lookup, so
  /// that a definition reachable from several entries is diagnosed once.
  void diagnoseTargetDirectly(
      ImportDiagnosticTarget target,
      llvm::SmallPtrSetImpl<const clang::Decl *> &visited);

  /// Emit any import diagnostics associated with the given Clang node.
  void diagnoseTargetDirectly(ImportDiagnosticTarget target) {
    llvm::SmallPtrSet<const clang::Decl *, 4> visited;
    diagnoseTargetDirectly(target, visited);
  }

private:
  static ImportDiagnosticTarget importDiagnosticTargetFromLookupTableEntry(
      SwiftLookupTable::SingleEntry entry);

  bool emitDiagnosticsForTarget(
      ImportDiagnosticTarget target,
      clang::SourceLocation fallbackLoc = clang::SourceLocation());

public:
  /// Determine the effective Clang context for the given Swift nominal type.
  EffectiveClangContext
  getEffectiveClangContext(const NominalTypeDecl *nominal);

  /// Attempts to import the name of \p decl with each possible
  /// ImportNameVersion. \p action will be called with each unique name.
  ///
  /// In this case, "unique" means either the full name is distinct or the
  /// effective context is distinct. This method does not attempt to handle
  /// "unresolved" contexts in any special way---if one name references a
  /// particular Clang declaration and the other has an unresolved context that
  /// will eventually reference that declaration, the contexts will still be
  /// considered distinct.
  ///
  /// If \p action returns false, the current name will \e not be added to the
  /// set of seen names.
  ///
  /// The active name is always first, followed by the other names in the order
  /// of ImportNameVersion::forEachOtherImportNameVersion.
  void forEachDistinctName(
      const clang::NamedDecl *decl,
      llvm::function_ref<bool(importer::ImportedName,
                              importer::ImportNameVersion)> action) {
    getNameImporter().forEachDistinctImportName(decl, CurrentVersion, action);
  }

  /// Dump the Swift-specific name lookup tables we generate.
  void dumpSwiftLookupTables();

  void setSinglePCHImport(std::optional<std::string> PCHFilename) {
    if (PCHFilename.has_value()) {
      assert(llvm::sys::path::extension(PCHFilename.value())
                 .ends_with(file_types::getExtension(file_types::TY_PCH)) &&
             "Single PCH imported filename doesn't have .pch extension!");
    }
    SinglePCHImport = PCHFilename;
  }

  /// If there was is a single .pch bridging header without other imported
  /// files, we can provide the PCH filename for declaration caching,
  /// especially in code completion.
  StringRef getSinglePCHImport() const {
    if (SinglePCHImport.has_value())
      return *SinglePCHImport;
    return StringRef();
  }

  /// List decls and imports from the implementation file at \p filename.
  llvm::Error
  lookupImplementationFileDeclsFromFile(StringRef filename,
    llvm::function_ref<void(const clang::Decl*)> receiver,
    llvm::function_ref<void(const swift::ImportDecl *)> receiverImports) const;

  /// List decls and imports from the bridging header respecting \p filter.
  void
  lookupImplementationFileDecls(llvm::function_ref<bool(ClangNode)> filter,
    llvm::function_ref<void(const clang::Decl*)> receiver,
    llvm::function_ref<void(const swift::ImportDecl *)> receiverImports) const;
};

class ImportDiagnosticAdder {
  ClangImporter::Implementation &impl;
  ImportDiagnosticTarget target;
  const clang::SourceLocation loc;

public:
  ImportDiagnosticAdder(
      ClangImporter::Implementation &impl, ImportDiagnosticTarget target,
      clang::SourceLocation loc)
      : impl(impl), target(target), loc(loc) {}

  void operator () (Diagnostic &&diag) {
    impl.addImportDiagnostic(target, std::move(diag), loc);
  }
};

namespace importer {
/// Whether this is a forward declaration of a type. We ignore forward
/// declarations in certain cases, and instead process the real declarations.
bool isForwardDeclOfType(const clang::Decl *decl);

/// Checks whether this type is bool or is a C++ enum with a bool underlying
/// type.
bool isBoolOrBoolEnumType(Type ty);

/// Determines which C array projection, besides the modern one, a declaration
/// involving \p type needs. \c Modern indicates that no C arrays are involved.
CArrayProjection getNeededCArrayCounterpartForType(clang::QualType type);

/// If \p modernType is the modern type of an imported fixed-size C array
/// ( \c InlineArray ), compute the legacy tuple type that would be used
/// for \p projection.
///
/// \param projection The projection to compute the type for. Legacy by default.
ImportedType
computeLegacyCArrayType(ImportedType modernType,
                        CArrayProjection projection = CArrayProjection::Legacy);

/// Determines which C array projection, besides the modern one, \p decl needs.
/// \c Modern indicates that no C array projections are involved.
CArrayProjection getNeededCArrayCounterpart(const clang::NamedDecl *decl);

/// Whether we should suppress the import of the given Clang declaration.
bool shouldSuppressDeclImport(const clang::Decl *decl);

/// Identifies certain UIKit constants that used to have overlay equivalents,
/// but are now renamed using the swift_name attribute.
bool isSpecialUIKitStructZeroProperty(const clang::NamedDecl *decl);

/// Identifies certain AppKit constants that have overlay equivalents but are
/// also annotated with SwiftName API Notes attributes at the same time. Older
/// Clang versions were silently dropping the API Notes attribute on those
/// constants.
bool isSpecialAppKitFunctionKeyProperty(const clang::NamedDecl *decl);

/// \returns true if \p a has the same underlying type as \p b after removing
/// any pointer/reference specifiers. Note that this does not currently look through
/// nested types other than pointers or references.
bool hasSameUnderlyingType(const clang::Type *a,
                           const clang::TemplateTypeParmDecl *b);

/// Map a generic parameter through its environment to the archetype and
/// return the archetype's existential (upper-bound) type, or a null type
/// if the parameter cannot be mapped.
Type getExistentialBoundForParam(GenericEnvironment *env, Type param);

/// Map a `clang::BuiltinType` to its Swift stdlib counterpart as listed in
/// `BuiltinMappedTypes.def`, if there is one.
[[nodiscard]] std::optional<StringRef>
getBuiltinTypeSwiftName(const clang::BuiltinType *bt);

/// Return the Swift type name if `ty` is a `clang::BuiltinType` with a Swift
/// counterpart.
[[nodiscard]] std::optional<StringRef> static inline getBuiltinTypeSwiftName(
    clang::QualType ty) {
  if (const auto *bt = ty->getAs<clang::BuiltinType>())
    return getBuiltinTypeSwiftName(bt);
  return std::nullopt;
}

/// Add command-line arguments for a normal import of Clang code.
void getNormalInvocationArguments(std::vector<std::string> &invocationArgStrs,
                                  ASTContext &ctx, bool ignoreClangTarget);

/// Add command-line arguments common to all imports of Clang code.
void addCommonInvocationArguments(std::vector<std::string> &invocationArgStrs,
                                  ASTContext &ctx,
                                  bool requiresBuiltinHeadersInSystemModules,
                                  bool needSystemVFSOverlay,
                                  bool ignoreClangTarget);

/// Finds a particular kind of nominal by looking through typealiases.
template <typename T>
T *dynCastIgnoringCompatibilityAlias(Decl *D) {
  static_assert(std::is_base_of<NominalTypeDecl, T>::value,
                "only meant for use with NominalTypeDecl and subclasses");
  if (auto *alias = dyn_cast_or_null<TypeAliasDecl>(D)) {
    if (!alias->isCompatibilityAlias())
      return nullptr;
    D = alias->getDeclaredInterfaceType()->getAnyNominal();
  }
  return dyn_cast_or_null<T>(D);
}

/// Finds a particular kind of nominal by looking through typealiases.
template <typename T>
T *castIgnoringCompatibilityAlias(Decl *D) {
  static_assert(std::is_base_of<NominalTypeDecl, T>::value,
                "only meant for use with NominalTypeDecl and subclasses");
  if (auto *alias = dyn_cast_or_null<TypeAliasDecl>(D)) {
    assert(alias->isCompatibilityAlias() &&
           "non-compatible typealias found where nominal was expected");
    D = alias->getDeclaredInterfaceType()->getAnyNominal();
  }
  return cast_or_null<T>(D);
}

class SwiftNameLookupExtension : public clang::ModuleFileExtension {
  std::unique_ptr<SwiftLookupTable> &pchLookupTable;
  LookupTableMap &lookupTables;
  ASTContext &swiftCtx;
  ClangSourceBufferImporter &buffersForDiagnostics;
  const PlatformAvailability &availability;

public:
  SwiftNameLookupExtension(std::unique_ptr<SwiftLookupTable> &pchLookupTable,
                           LookupTableMap &tables, ASTContext &ctx,
                           ClangSourceBufferImporter &buffersForDiagnostics,
                           const PlatformAvailability &avail)
      : // Update in response to D97702 landing.
        clang::ModuleFileExtension(), pchLookupTable(pchLookupTable),
        lookupTables(tables), swiftCtx(ctx),
        buffersForDiagnostics(buffersForDiagnostics), availability(avail) {}

  clang::ModuleFileExtensionMetadata getExtensionMetadata() const override;
  void hashExtension(ExtensionHashBuilder &HBuilder) const override;

  std::unique_ptr<clang::ModuleFileExtensionWriter>
  createExtensionWriter(clang::ASTWriter &writer) override;

  std::unique_ptr<clang::ModuleFileExtensionReader>
  createExtensionReader(const clang::ModuleFileExtensionMetadata &metadata,
                        clang::ASTReader &reader,
                        clang::serialization::ModuleFile &mod,
                        const llvm::BitstreamCursor &stream) override;
};

/// Determines whether the given swift_attr attribute describes the main
/// actor.
bool isMainActorAttr(const clang::SwiftAttrAttr *swiftAttr);

/// Determines whether the given swift_attr controls mutability
bool isMutabilityAttr(const clang::SwiftAttrAttr *swiftAttr);

/// Apply an attribute to a function type.
static inline Type applyToFunctionType(
    Type type, llvm::function_ref<ASTExtInfo(ASTExtInfo)> transform) {
  // Recurse into optional types.
  if (Type objectType = type->getOptionalObjectType()) {
    return OptionalType::get(applyToFunctionType(objectType, transform));
  }

  // Apply transform to function types.
  if (auto funcType = type->getAs<FunctionType>()) {
    auto newExtInfo = transform(funcType->getExtInfo());
    if (!newExtInfo.isEqualTo(funcType->getExtInfo(), /*useClangTypes=*/true))
      return FunctionType::get(funcType->getParams(), /* yields */ {},
                               funcType->getResult(), newExtInfo);
  }

  return type;
}

inline std::optional<const clang::EnumDecl *>
findAnonymousEnumForTypedef(ClangImporter::Implementation &Impl,
                            const clang::TypedefType *typedefType) {
  auto *typedefDecl = typedefType->getDecl();
  auto *lookupTable = Impl.findLookupTable(typedefDecl->getOwningModule());

  auto foundDecls = lookupTable->lookup(
      SerializedSwiftName(typedefDecl->getName()), EffectiveClangContext());

  auto found =
      llvm::find_if(foundDecls, [](SwiftLookupTable::SingleEntry decl) {
        return isa<clang::NamedDecl *>(decl) &&
               isa<clang::EnumDecl>(cast<clang::NamedDecl *>(decl));
      });

  if (found != foundDecls.end()) {
    return cast<clang::EnumDecl>(cast<clang::NamedDecl *>(*found));
  }

  // If a swift_private attribute has been attached to the enum, its name will
  // be prefixed with two underscores
  llvm::SmallString<32> swiftPrivateName;
  swiftPrivateName += "__";
  swiftPrivateName += typedefDecl->getName();
  foundDecls = lookupTable->lookup(
      SerializedSwiftName(Impl.SwiftContext.getIdentifier(swiftPrivateName)),
      EffectiveClangContext());

  auto swiftPrivateFound =
      llvm::find_if(foundDecls, [](SwiftLookupTable::SingleEntry decl) {
        return isa<clang::NamedDecl *>(decl) &&
               isa<clang::EnumDecl>(cast<clang::NamedDecl *>(decl)) &&
               cast<clang::NamedDecl *>(decl)
                   ->hasAttr<clang::SwiftPrivateAttr>();
      });

  if (swiftPrivateFound != foundDecls.end()) {
    return cast<clang::EnumDecl>(cast<clang::NamedDecl *>(*swiftPrivateFound));
  }

  return std::nullopt;
}

/// Construct the imported Swift name for an imported Clang operator kind,
/// e.g., \c "__operatorPlus" for Clang::OO_Plus.
///
/// Returns an empty identifier (internally, a nullptr) when \a op does not
/// represent an actual operator, i.e., OO_None or NUM_OVERLOADED_OPERATORS.
Identifier getOperatorName(ASTContext &ctx, clang::OverloadedOperatorKind op);

/// Construct the imported Swift name corresponding to an operator identifier,
/// e.g., \c "__operatorPlus" for \c "+".
///
/// Returns an empty identifier (internally, a nullptr) when \a op does not
/// correspond to an overloaded C++ operator.
Identifier getOperatorName(ASTContext &ctx, Identifier op);

/// Alternative to \c NominalTypeDecl::lookupDirect for an imported C++ record,
/// which does not load (and hence deserialize) extensions of \p decl.
TinyPtrVector<ValueDecl *> lookupDirectWithoutExtensions(NominalTypeDecl *decl,
                                                         DeclName name);

/// Whether Clang can declare the implicit special members of \a record.
/// Requires that \a record is complete and not dependent.
bool canDeclareSpecialMembers(const clang::CXXRecordDecl *record);

/// Whether \p decl carries one of the given swift_attrs. For a class template
/// specialization that has not been instantiated yet, this reads the
/// attributes of its template; see getSwiftAttrSource.
bool hasSwiftAttribute(const clang::Decl *decl, ArrayRef<StringRef> attrs);
bool hasOwnedValueAttr(const clang::RecordDecl *decl);
bool hasUnsafeAPIAttr(const clang::Decl *decl);
bool hasIteratorAPIAttr(const clang::Decl *decl);

/// Whether \p method is imported as a \c mutating Swift method.
bool isCXXMethodMutating(const clang::CXXMethodDecl *method);

/// Whether \p param is explicitly annotated as not escaping its function, with
/// either \c [[clang::noescape]] or \c SWIFT_NOESCAPE. The two are treated the
/// same, but \c SWIFT_NOESCAPE has no effect on the C++ function type, and it
/// is ignored on C++ reference parameters, which Swift already treats as
/// non-escaping, like the implicit object parameter of a member function. A
/// reference to a block is the exception, since the block is imported as a
/// closure.
bool isNoEscapeParam(const clang::ParmVarDecl *param);

bool hasNonEscapableAttr(const clang::RecordDecl *decl);
bool hasNonCopyableAttr(const clang::RecordDecl *decl);
bool hasEscapableAttr(const clang::RecordDecl *decl);

/// Whether the C++ escapability of \p type is known to be non-Escapable. An
/// unknown escapability does not count.
bool isNonEscapable(Evaluator &evaluator, const clang::Type *type,
                    ClangImporter::Implementation *impl);

/// The \c @_refCountedPtr attribute marking \p decl as a reference counting
/// smart pointer, or null if it does not have one.
CustomAttr *getRefCountedPtrAttr(Decl *decl);

/// The macro that spells \p attr in a header, e.g. \c SWIFT_SELF_CONTAINED for
/// \c swift_attr("Escapable"), for use in diagnostics. Falls back to the
/// attribute string itself when it has no documented macro.
StringRef getPrettySwiftAttributeName(const clang::SwiftAttrAttr *attr);

/// Whether \p attr is an escapability annotation: SWIFT_SELF_CONTAINED,
/// SWIFT_VIEW or SWIFT_SELF_CONTAINED_IF.
bool isEscapabilityAnnotation(const clang::SwiftAttrAttr *attr);

/// Whether \p attr is a copyability annotation: SWIFT_NONCOPYABLE (also spelled
/// by SWIFT_NONCOPYABLE_WITH_DESTROY) or SWIFT_COPYABLE_IF.
bool isCopyabilityAnnotation(const clang::SwiftAttrAttr *attr);

/// Returns how Swift can copy and move values of \p type. If \p asBase is true,
/// checks \p type as a base class of another record, i.e., treats its own
/// protected special members as accessible.
CxxValueSemanticsKind
getCxxValueSemanticsKind(const clang::Type *type,
                         ClangImporter::Implementation &Impl,
                         bool asBase = false);

/// Whether \p type is a C++ record that Swift cannot use as a value only
/// because it has a protected destructor, copy constructor, or move
/// constructor, so that it can still be a base class of an imported record.
bool isUsableOnlyAsBase(const clang::Type *type,
                        ClangImporter::Implementation &Impl);

/// A protected special member of a C++ record, and the reason it makes the
/// record unusable as a value.
struct ProtectedSpecialMember {
  const clang::CXXMethodDecl *member;
  UnusableForeignType::Reason reason;
};

/// Returns the protected destructor of \p decl if it has one, and otherwise
/// its protected copy or move constructor (in that order), if any.
///
/// For a record that \c isUsableOnlyAsBase, the result is the member that
/// makes it unusable as a value.
std::optional<ProtectedSpecialMember>
findProtectedSpecialMember(const clang::CXXRecordDecl *decl);

/// Emit the diagnostics related to the copyability of \p type.
void diagnoseCxxValueSemantics(const clang::Type *type,
                               ClangImporter::Implementation &Impl);

/// Create the implicit 'newValue' parameter of a synthesized setter.
ParamDecl *createNewValueParam(ASTContext &ctx, Type type, DeclContext *dc);

/// Build forwarding argument expressions for a set of clang parameters.
/// Parameters with rvalue reference types or move-only value types are wrapped
/// in a static_cast to preserve move semantics. \p loc must be valid: checking
/// the cast may instantiate the parameter type there.
SmallVector<clang::Expr *>
buildClangForwardingArgs(clang::ASTContext &clangCtx, clang::Sema &clangSema,
                         ArrayRef<clang::ParmVarDecl *> params,
                         clang::SourceLocation loc,
                         ClangImporter::Implementation &impl);

/// Print the name of \p decl for a request's \c simple_display, falling back
/// to a placeholder for an anonymous or otherwise unnamed record.
void printRecordName(llvm::raw_ostream &out, const clang::RecordDecl *decl);

/// Whether the type of any base class or field of \p decl satisfies \p pred.
/// Bases are visited before fields; a non-C++ record has no bases.
bool anySubobjectTypeSatisfies(
    const clang::RecordDecl *decl,
    llvm::function_ref<bool(clang::QualType)> pred);

bool isViewType(clang::Sema &sema, const clang::CXXRecordDecl *decl);

/// Determine whether \p type is a "direct view": a pointer or reference to a
/// self-contained pointee, or a record (including a class template
/// specialization) in which every field and base is either self-contained or
/// itself a direct view. Here "self-contained" means escapable
/// (SWIFT_SELF_CONTAINED or inferred), a foreign reference type, or a type
/// with the import_owned attribute; a type explicitly marked unsafe is
/// never self-contained. Incomplete/forward-declared types, `void` pointees,
/// and function pointees are never direct views.
///
/// This is meant to be called on types that are imported as views, i.e. types
/// that are non-escapable.
bool isDirectViewType(const clang::Type *type, Evaluator &eval);
bool isDirectViewType(const clang::Decl *decl, ASTContext &swiftCtx);

/// Whether \p decl is a C++ record that is really a Swift class type exposed
/// back to C++ (annotated with a Swift \c external_source_symbol attribute and
/// derived from \c swift::RefCountedClass).
bool isSwiftClassType(const clang::CXXRecordDecl *decl);

/// Why \p recordDecl's escapability is unknown, or nothing when it is known --
/// or when no reason could be attributed, since a note that cannot be justified
/// is worse than none.
///
/// Shares the ClangTypeEscapability computation rather than repeating it.
std::optional<CxxUnknownEscapability>
explainUnknownEscapability(const clang::RecordDecl *recordDecl,
                           ASTContext &ctx);

/// Which part of \p recordDecl made it unsafe, or nothing when it is not.
///
/// Shares the ClangDeclExplicitSafety walk rather than repeating it, so the
/// reason cannot contradict the verdict. \p isClass must match how the record is
/// imported: besides its own annotations, a type imported as a class is unsafe
/// only because of its bases and template arguments, never its fields, so
/// asking under the wrong rules can answer that a record is safe when the
/// compiler treats it as unsafe.
std::optional<CxxUnsafetyExplanation>
explainRecordUnsafety(const clang::RecordDecl *recordDecl, ASTContext &ctx,
                      bool isClass);

/// Whether the C++ method \p method can be safely used in Swift, i.e. it is not
/// a projection that could yield a dangling pointer/reference/iterator. Methods
/// that are not safe are imported under a \c __<name>Unsafe name and/or marked
/// \c @unsafe. See also PrintOptions::SkipUnsafeCXXMethods.
///
/// Returns which rule decided that, so a diagnostic can explain it, or nothing
/// when the method needs no rename. With \p ignoreReturnsIndependentValue, the
/// answer is the one the method would get without
/// SWIFT_RETURNS_INDEPENDENT_VALUE.
std::optional<CxxUnsafetyReason>
shouldRenameCXXMethodAsUnsafe(const clang::CXXMethodDecl *method,
                              ASTContext &ctx,
                              bool ignoreReturnsIndependentValue = false);

/// Why SWIFT_RETURNS_INDEPENDENT_VALUE has no effect on a function: its result
/// cannot depend on the lifetime of anything.
struct RedundantReturnsIndependentValue {
  /// The order of the cases matches returns_independent_value_has_no_effect.
  enum Kind : unsigned {
    ReturnsEscapable,
    ConstructsEscapable,
    ReturnsPointerToForeignReference,
    ReturnsReferenceToForeignReference,
    ReturnsVoid,
  } kind;
  /// The Escapable type, the foreign reference type, or 'void'.
  clang::QualType type;
};

/// Whether SWIFT_RETURNS_INDEPENDENT_VALUE on \p decl is redundant because its
/// result is 'void', an Escapable value or a pointer or reference to a foreign
/// reference type. Returns nothing if the annotation is absent or has an
/// effect, and for a declaration the importer synthesized. A result type that
/// depends on a template parameter is never reported, since another
/// instantiation may need the annotation. Objective-C methods are not checked:
/// the annotation is meant for C and C++ functions.
std::optional<RedundantReturnsIndependentValue>
getRedundantReturnsIndependentValue(const clang::FunctionDecl *decl,
                                    ASTContext &ctx);

/// Whether \p type is a pointer or reference to a foreign reference type.
bool clangTypeIsForeignReference(clang::QualType type, ASTContext &ctx);

/// The SWIFT_STABLE_VIEW annotation of \p decl or any of its redeclarations,
/// if there is one.
const clang::SwiftAttrAttr *getStableViewAttr(const clang::FunctionDecl *decl);

/// Why SWIFT_STABLE_VIEW has no effect on a function. The order of the cases
/// matches stable_view_has_no_effect.
enum class RedundantStableView : unsigned {
  NoForeignReferenceSource,
  UnsupportedResult,
  Constructor,
  OverloadedOperator,
  PropertyAccessor,
};

/// Why SWIFT_STABLE_VIEW on \p decl has no effect: it only affects functions
/// returning a std::span, a __counted_by pointer, a reference or a __single
/// pointer that depends on a foreign reference type through 'lifetimebound' on
/// 'this' or a parameter.
/// Returns nothing if the annotation is absent or has an effect, and for a
/// declaration the importer synthesized. In a template instantiation, a result
/// or source type that depends on a template parameter is not reported, since
/// the annotation may have an effect for other template arguments.
std::optional<RedundantStableView>
getRedundantStableView(const clang::FunctionDecl *decl, ASTContext &ctx);

inline clang::QualType desugarIfBoundsAttributed(clang::QualType type) {
  if (auto BAT = dyn_cast<clang::BoundsAttributedType>(type))
    return BAT->desugar();
  if (auto VT = dyn_cast<clang::ValueTerminatedType>(type))
    return VT->desugar();
  if (auto AT = dyn_cast<clang::AttributedType>(type))
    switch (AT->getAttrKind()) {
      case clang::attr::PtrUnsafeIndexable:
      case clang::attr::PtrSingle:
        return AT->desugar();
      default:
        break;
    }
  return type;
}

/// Whether \p type is a `__single` pointer, i.e. one that is either null or
/// points to a single element. `__terminated_by` and `__counted_by` pointers
/// are not considered single, even though they may also be spelled `__single`.
/// The attribute is sugar in attribute-only mode, so it is lost when a
/// template argument is canonicalized, e.g. in `T *` with `T = int *__single`.
inline bool isSinglePointerType(clang::QualType type) {
  return type->isSinglePointerType() && !type->isValueTerminatedType() &&
         !type->isBoundsAttributedType();
}

/// Option set enums are sometimes imported as typedefs which assign a name to
/// the type, but are unavailable in Swift.
///
/// If given such a typedef, this helper function retrieves and imports the
/// underlying enum type. Returns an empty ImportedType otherwise.
///
/// If \a type is an elaborated type, it should be desugared first.
ImportedType findOptionSetEnum(clang::QualType type,
                               ClangImporter::Implementation &Impl);

/// Find value declarations in the same module as the given Clang declaration
/// and with the given name.
///
/// The name we're looking for is the Swift name.
TinyPtrVector<ValueDecl *> getValueDeclsForName(NominalTypeDecl *decl,
                                                StringRef name);

template <typename T>
SmallVector<const T *, 1>
getImplicitObjectParamAnnotations(const clang::FunctionDecl *FD) {
  SmallVector<const T *, 1> result;
  const clang::TypeSourceInfo *TSI = FD->getTypeSourceInfo();
  if (!TSI)
    return result;
  clang::AttributedTypeLoc ATL;
  for (clang::TypeLoc TL = TSI->getTypeLoc();
       (ATL = TL.getAsAdjusted<clang::AttributedTypeLoc>());
       TL = ATL.getModifiedLoc()) {
    if (auto attr = ATL.getAttrAs<T>())
      result.push_back(attr);
  }
  return result;
}

template <typename T>
const T *getFirstImplicitObjectParamAnnotation(const clang::FunctionDecl *FD) {
  auto attrs = getImplicitObjectParamAnnotations<T>(FD);
  return attrs.empty() ? nullptr : attrs.front();
}

/// Whether \p method is the dereference operator of \c std::unique_ptr or
/// \c std::shared_ptr, whose result is imported as depending on \c self.
bool isSmartPointerDereference(const clang::CXXMethodDecl *method);

/// Compute the foreign reference type info for \p decl without consulting or
/// populating the \c ForeignReferenceTypeInfoRequest cache.
///
/// Prefer \c ForeignReferenceTypeInfoRequest in almost all cases. This function
/// should only be used when the result must not be cached, with a Clang decl
/// that belongs to a short-lived clang::ASTContext (caching that pointer can
/// lead to spurious false cache hits).
ForeignReferenceTypeInfo
getUncachedForeignReferenceTypeInfo(const clang::RecordDecl *decl);

/// Emit diagnostics related to foreign reference types for \a decl.
bool diagnoseForeignReferenceType(const clang::CXXRecordDecl *decl,
                                  ClangImporter::Implementation &Impl);

/// Validate the custom retain/release operations of the foreign reference type
/// \p classDecl, emitting diagnostics for any problems.
///
/// For an FRT that inherits its reference-counting operations from a base FRT,
/// this function synthesizes and imports forwarding methods into \p classDecl.
///
/// On success, this records the resolved (retain, release) Clang functions
/// (or null functions, for an immortal type) via
/// \c ClangImporter::Implementation::setForeignReferenceTypeOperations so that
/// they can be looked up during IRGen.
void checkRetainReleaseFunctions(ClassDecl *classDecl,
                                 ClangImporter::Implementation &Impl);

/// Returns true if \p method overrides a virtual member retain or release operation.
bool isOverrideOfRetainReleaseMethod(const clang::CXXMethodDecl *method,
                                     StringRef swiftBaseName,
                                     Evaluator &evaluator);

/// Whether Swift copies and destroys values of \p nominal by copying and
/// destroying its storage.
bool hasExposedStorage(const NominalTypeDecl *nominal);

/// Returns the module \p Node comes from, or \c nullptr if \p Node does not
/// have a valid owning module.
///
/// Note that \p Node cannot itself be a clang::Module.
const clang::Module *getClangOwningModule(ClangNode Node,
                                          const clang::ASTContext &ClangCtx);
} // end namespace importer
} // end namespace swift

#endif
