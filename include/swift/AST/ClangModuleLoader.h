//===--- ClangModuleLoader.h - Clang Module Loader Interface ----*- C++ -*-===//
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

#ifndef SWIFT_AST_CLANG_MODULE_LOADER_H
#define SWIFT_AST_CLANG_MODULE_LOADER_H

#include "swift/AST/ModuleLoader.h"
#include "swift/AST/SubstitutionMap.h"
#include "swift/AST/TypeAlignments.h"
#include "swift/Basic/Assertions.h"
#include "swift/Basic/TaggedUnion.h"
#include "clang/AST/DeclTemplate.h"
#include "llvm/ADT/PointerIntPair.h"
#include "llvm/Support/ErrorHandling.h"

namespace clang {
class ASTContext;
class CompilerInstance;
class CXXConstructorDecl;
class Decl;
class FunctionDecl;
class Module;
class Preprocessor;
class RecordDecl;
class Sema;
class TargetInfo;
class Type;
class SourceLocation;
} // namespace clang

namespace swift {

enum class CArrayProjection : uint8_t;
class ClangInheritanceInfo;
class ClangNode;
class ConcreteDeclRef;
class ConstructorDecl;
class Decl;
class FuncDecl;
class NominalTypeDecl;
class VarDecl;
class DeclContext;
class EffectiveClangContext;
class SwiftLookupTable;
class ValueDecl;
class VisibleDeclConsumer;

/// Represents the different namespaces for types in C.
///
/// A simplified version of clang::Sema::LookupKind.
enum class ClangTypeKind {
  Typedef,
  ObjCClass = Typedef,
  /// Structs, enums, and unions.
  Tag,
  ObjCProtocol,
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
  };

  /// Whether a C++ record that Swift copies and destroys field by field is
  /// unusable if one of its C++ base classes is unusable for \p reason.
  ///
  /// A reason is inherited when it applies to the base class subobject of a
  /// derived record as well as to values of the base class itself.
  static bool isInheritedByDerivedClasses(Reason reason) {
    switch (reason) {
    case Reason::UnreachableForeignReferenceType:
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

/// A path for serializing a declaration.
class StableSerializationPath {
public:
  struct ExternalPath {
    enum ComponentKind {
      /// A named record type (but not a template specialization)
      Record,

      /// A named enum type
      Enum,

      /// A C++ namespace
      Namespace,

      /// A typedef
      Typedef,

      /// A typedef's anonymous tag declaration.  Identifier is empty.
      TypedefAnonDecl,

      /// An Objective-C interface.
      ObjCInterface,

      /// An Objective-C protocol.
      ObjCProtocol,
    };

    static bool requiresIdentifier(ComponentKind kind) {
      return kind != TypedefAnonDecl;
    }

    SmallVector<std::pair<ComponentKind, Identifier>, 2> Path;

    void add(ComponentKind kind, Identifier name) {
      Path.push_back({kind, name});
    }
  };
private:
  TaggedUnion<void, const Decl *, ExternalPath> Union;

public:
  StableSerializationPath() {}
  StableSerializationPath(const Decl *d) : Union(d) {}
  StableSerializationPath(ExternalPath ext) : Union(ext) {}

  explicit operator bool() const { return !Union.empty(); }

  bool isSwiftDecl() const { return Union.isa<const Decl*>(); }
  const Decl *getSwiftDecl() const {
    assert(isSwiftDecl());
    return Union.get<const Decl*>();
  }

  bool isExternalPath() const { return Union.isa<ExternalPath>(); }
  const ExternalPath &getExternalPath() const {
    assert(isExternalPath());
    return Union.get<ExternalPath>();
  }

  SWIFT_DEBUG_DUMP;
  void dump(raw_ostream &os) const;
};

class ClangModuleLoader : public ModuleLoader {
private:
  virtual void anchor() override;

protected:
  using ModuleLoader::ModuleLoader;

public:
  /// This module loader's Clang instance may be configured with a different
  /// (higher) OS version than the compilation target itself in order to be able
  /// to load pre-compiled Clang modules that are aligned with the broader SDK,
  /// and match the SDK deployment target against which Swift modules are also
  /// built.
  ///
  /// In this case, we must use the Swift compiler's OS version triple when
  /// performing codegen, and the importer's Clang instance OS version triple
  /// during module loading. `getModuleAvailabilityTarget` is for module-loading
  /// clients only, and uses the latter.
  ///
  /// (The implementing `ClangImporter` class maintains separate Target info
  /// for use by IRGen/CodeGen clients)
  virtual clang::TargetInfo &getModuleAvailabilityTarget() const = 0;

  virtual CArrayProjection getVisibleCArrayProjection() const = 0;

  virtual clang::ASTContext &getClangASTContext() const = 0;
  virtual clang::Preprocessor &getClangPreprocessor() const = 0;
  virtual clang::Sema &getClangSema() const = 0;
  virtual const clang::CompilerInstance &getClangInstance() const = 0;
  virtual void printStatistics() const = 0;
  virtual void dumpSwiftLookupTables() const = 0;

  /// Returns the module that contains imports and declarations from all loaded
  /// header files.
  virtual ModuleDecl *getImportedHeaderModule() const = 0;

  /// Retrieves the Swift wrapper for the given Clang module, creating
  /// it if necessary.
  virtual ModuleDecl *
  getWrapperForModule(const clang::Module *mod,
                      bool returnOverlayIfPossible = false) const = 0;

  /// Adds a new search path to the Clang CompilerInstance, as if specified with
  /// -I or -F.
  ///
  /// \returns true if there was an error adding the search path.
  virtual bool addSearchPath(StringRef newSearchPath, bool isFramework,
                             bool isSystem) = 0;

  /// Determine whether \c overlayDC is within an overlay module for the
  /// imported context enclosing \c importedDC.
  ///
  /// This routine is used for various hacks that are only permitted within
  /// overlays of imported modules, e.g., Objective-C bridging conformances.
  virtual bool
  isInOverlayModuleForImportedModule(const DeclContext *overlayDC,
                                     const DeclContext *importedDC) = 0;

  /// Look for declarations associated with the given name.
  ///
  /// \param name The name we're searching for.
  virtual void lookupValue(DeclName name, VisibleDeclConsumer &consumer) = 0;

  /// Look up a type declaration by its Clang name.
  ///
  /// Note that this method does no filtering. If it finds the type in a loaded
  /// module, it returns it. This is intended for use in reflection / debugging
  /// contexts where access is not a problem.
  virtual void
  lookupTypeDecl(StringRef clangName, ClangTypeKind kind,
                 llvm::function_ref<void(TypeDecl *)> receiver) = 0;

  /// Look up type a declaration synthesized by the Clang importer itself, using
  /// a "related entity kind" to determine which type it should be. For example,
  /// this can be used to find the synthesized error struct for an
  /// NS_ERROR_ENUM.
  ///
  /// Note that this method does no filtering. If it finds the type in a loaded
  /// module, it returns it. This is intended for use in reflection / debugging
  /// contexts where access is not a problem.
  virtual void
  lookupRelatedEntity(StringRef clangName, ClangTypeKind kind,
                      StringRef relatedEntityKind,
                      llvm::function_ref<void(TypeDecl *)> receiver) = 0;

  /// Imports a clang decl directly, rather than looking up its name.
  virtual Decl *importDeclDirectly(const clang::NamedDecl *decl) = 0;

  /// Register a Clang declaration synthesized by the importer so that it is
  /// discoverable by Swift name lookup and so that it can be resolved when
  /// a cross-reference to it is deserialized (e.g., during SIL cross-module
  /// optimization).
  ///
  /// Declarations are added to the SwiftLookupTable for the \a anchorDecl
  /// as well as the one for its owning module, to handle the case where a C++
  /// namespace spans across multiple Clang modules.
  ///
  /// Also mark \a synthesizedDecl as always-visible.
  ///
  /// \param synthesizedDecl The synthesized Clang function to register.
  /// \param anchorDecl The Clang declaration whose SwiftLookupTable(s)
  /// the declaration should be registered in. Pass the enclosing record for a
  /// synthesized member, or \p synthesizedDecl itself for a translation-unit
  /// -level thunk.
  virtual void
  registerSynthesizedClangDecl(clang::FunctionDecl *synthesizedDecl,
                               const clang::Decl *anchorDecl) = 0;

  /// Returns a decl that was imported earlier or null if it was not found in
  /// the cache.
  virtual Decl *lookupImportedDecl(const clang::NamedDecl *decl) = 0;

  /// Clones an imported \param decl from its base class to its derived class
  /// \param newContext where it is inherited. Its access level is determined
  /// with respect to \param inheritance, which signifies whether \param decl
  /// was inherited via C++ public/protected/private inheritance.
  ///
  /// This function uses a cache so that it is idempotent; successive
  /// invocations will only generate one cloned ValueDecl (and all return
  /// a pointer to it). Returns a NULL pointer upon failure.
  virtual ValueDecl *importBaseMemberDecl(ValueDecl *decl,
                                          DeclContext *newContext,
                                          ClangInheritanceInfo inheritance) = 0;

  /// Returns the original method if \param decl is a clone from a base class
  virtual ValueDecl *getOriginalForClonedMember(const ValueDecl *decl) = 0;

  /// If \param decl is a synthesized thunk for a virtual method of a foreign
  /// reference type, returns the originally-imported (un-thunked) method.
  virtual FuncDecl *getOriginalForVirtualThunk(const FuncDecl *decl) = 0;

  /// If \param ctor is an initializer of a C++ foreign reference type that
  /// was synthesized as a static factory for a C++ constructor, returns that
  /// constructor.
  virtual const clang::CXXConstructorDecl *
  getOriginalForeignReferenceConstructor(const ConstructorDecl *ctor) = 0;

  /// If \param decl is an imported C++ method that overrides a method of a C++
  /// class imported as one of its Swift superclasses, returns the imported
  /// member for the overridden method.
  virtual ValueDecl *getOverriddenSuperclassMember(const ValueDecl *decl) = 0;

  /// If \param decl is an accessor or operator function the importer
  /// synthesized around an imported function, returns that function.
  virtual ValueDecl *getForwardingSource(const ValueDecl *decl) = 0;

  /// Returns the forwarding method in the derived class that calls the base
  /// method.
  virtual ValueDecl *getCalledBaseCxxMethod(const ValueDecl *decl) = 0;

  /// Returns the (retain, release) Clang functions that implement the custom
  /// reference counting of the foreign reference type with Clang record
  /// \p decl, or {nullptr, nullptr} if it has no custom reference counting
  /// (i.e. it is immortal or not a valid foreign reference type).
  virtual std::pair<const clang::FunctionDecl *, const clang::FunctionDecl *>
  getForeignReferenceTypeOperations(const clang::RecordDecl *decl) = 0;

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
  virtual UnusableForeignType exposesUnusableForeignType(Type type) = 0;

  /// Emits notes that point to the C++ declarations that make \p type
  /// unusable, if any. Call this right after diagnosing a use of \p type, so
  /// that the notes are attached to that diagnostic.
  virtual void noteUnusableForeignTypeCause(UnusableForeignType type) = 0;

  /// Returns true if we synthesize this member for every type so no need to
  /// clone it for the derived classes.
  virtual bool isMemberSynthesizedPerType(const ValueDecl *decl) = 0;

  /// Check and emit diagnostics for calls to \param funcDecl.
  virtual void checkCalledClangFunction(const ValueDecl *funcDecl,
                                        SourceLoc callSiteLoc) = 0;

  /// Emits diagnostics for any declarations named name
  /// whose direct declaration context is a TU.
  virtual void diagnoseTopLevelValue(const DeclName &name) = 0;

  /// Emit diagnostics for declarations named name that are members
  /// of the provided baseType.
  virtual void diagnoseMemberValue(const DeclName &name,
                                   const Type &baseType) = 0;

  /// Instantiate and import class template using given arguments.
  ///
  /// This method will find the clang::ClassTemplateSpecialization decl if
  /// it already exists, or it will create one. Then it will import this
  /// decl the same way as we import typedeffed class templates - using
  /// the hidden struct prefixed with `__CxxTemplateInst`.
  virtual StructDecl *
  instantiateCXXClassTemplate(clang::ClassTemplateDecl *decl,
                      ArrayRef<clang::TemplateArgument> arguments) = 0;

  /// Instantiate and import the C++ function template \p decl with \p subst.
  /// Failures are diagnosed at \p loc, the reference that needs the
  /// specialization.
  virtual ConcreteDeclRef
  getCXXFunctionTemplateSpecialization(SubstitutionMap subst, ValueDecl *decl,
                                       SourceLoc loc) = 0;

  /// Try to parse the string as a Clang function type.
  ///
  /// Returns null if there was a parsing failure.
  virtual const clang::Type *parseClangFunctionType(StringRef type,
                                                    SourceLoc loc) const = 0;

  /// Print the Clang type.
  virtual void printClangType(const clang::Type *type,
                              llvm::raw_ostream &os) const = 0;

  /// Try to find a stable serialization path for the given declaration,
  /// if there is one.
  virtual StableSerializationPath
  findStableSerializationPath(const clang::Decl *decl) const = 0;

  /// Try to resolve a stable serialization path down to the original
  /// declaration.
  virtual const clang::Decl *
  resolveStableSerializationPath(const StableSerializationPath &path) const = 0;

  struct SerializableInfo {
    bool Serializable;
    bool HasSwiftDecl;
  };

  /// Determine whether the given type is serializable.
  ///
  /// If \c checkCanonical is true, checks the canonical type,
  /// not the given possibly-sugared type.  In general:
  ///  - non-canonical representations should be preserving the
  ///    sugared type even if it isn't serializable, since that
  ///    maintains greater source fidelity;
  ///  - semantic checks need to be checking the serializability
  ///    of the canonical type, since it's always potentially
  ///    necessary to serialize that (e.g. in SIL); and
  ///  - serializers can try to serialize the sugared type to
  ///    maintain source fidelity and just fall back on the canonical
  ///    type if that's not possible.
  ///
  /// The expectation here is that this predicate is meaningful
  /// independent of the actual form of serialization: the types
  /// that we can't reliably binary-serialize without an absolute
  /// Clang AST cross-reference are the same types that won't
  /// reliably round-trip through a textual format.  At the very
  /// least, it's probably best to use conservative predicates
  /// that work both ways so that language behavior doesn't differ
  /// based on subtleties like the target module interface format.
  virtual SerializableInfo isSerializable(const clang::Type *type,
                                          bool checkCanonical) const = 0;

  /// Instantiate the C++ function template \p func with \p subst. Failures
  /// are diagnosed at \p loc, the reference that needs the specialization.
  virtual clang::FunctionDecl *
  instantiateCXXFunctionTemplate(ASTContext &ctx,
                                 clang::FunctionTemplateDecl *func,
                                 SubstitutionMap subst, SourceLoc loc) = 0;

  virtual bool isCXXMethodMutating(const clang::CXXMethodDecl *method) = 0;

  /// Determine whether the given C++ record is non-copyable (move-only) as
  /// imported into Swift.
  virtual bool isCxxMoveOnlyType(const clang::CXXRecordDecl *decl) = 0;

  virtual bool isUnsafeCXXMethod(const FuncDecl *func) = 0;

  /// Emit a note explaining why \p decl or \p type was imported as unsafe,
  /// located at the responsible C++ declaration.
  ///
  /// Emits nothing when the entity did not come from C++, when the unsafety
  /// was spelled out in the header, or when no reason can be attributed with
  /// confidence: a missing explanation is preferable to a wrong one.
  ///
  /// \param decl The unsafe declaration, or null when only a type is known.
  /// \param type The unsafe type, or null when only a declaration is known.
  /// \param useLoc Fallback location, used if the C++ location is invalid.
  virtual void diagnoseCxxUnsafetyReason(const ValueDecl *decl, Type type,
                                         SourceLoc useLoc) = 0;

  virtual FuncDecl *getDefaultArgGenerator(const clang::ParmVarDecl *param) = 0;

  /// Constructor that converts a foreign reference to the SWIFT_REFCOUNTED_PTR
  /// \p smartPtr, or null if \p smartPtr is not a valid SWIFT_REFCOUNTED_PTR.
  virtual ConstructorDecl *
  getRefCountedPtrBridgingCtor(NominalTypeDecl *smartPtr) = 0;

  /// Determine whether this is a functional C++ type, e.g. std::function, for
  /// which Swift provides a synthesized constructor that takes a Swift closure
  /// as the single parameter.
  virtual bool
  needsClosureConstructor(const clang::CXXRecordDecl *recordDecl) const = 0;

  /// Determine whether this is an instantiation of the __SwiftFunctionWrapper
  /// type, which wraps around a Swift closure along with its context.
  virtual bool isSwiftFunctionWrapper(const clang::RecordDecl *decl) const = 0;
  virtual bool isDeconstructedSwiftClosure(const clang::Type* type) const = 0;

  /// Given a functional C++ type, e.g. std::function, determine the
  /// corresponding C++ closure type.
  ///
  /// \see needsClosureConstructor
  virtual const clang::FunctionType *extractCXXFunctionType(
      const clang::CXXRecordDecl *functionalTypeDecl) const = 0;

  virtual FuncDecl *
  getAvailabilityDomainPredicate(const clang::VarDecl *var) = 0;

  virtual std::optional<Type>
  importFunctionReturnType(const clang::FunctionDecl *clangDecl,
                           DeclContext *dc) = 0;

  /// Imports the Swift type of the imported Clang variable \p VD.
  ///
  /// \p VD - The imported Swift `VarDecl`; requires
  /// `isa<clang::VarDecl>(VD->getClangDecl())`. This method may mutate \p VD
  /// based on the computed type and may adjust the computed type based on
  /// attributes on \p VD.
  ///
  /// \returns The imported Swift type, or an `ErrorType` on failure.
  virtual Type importVarDeclType(VarDecl *VD) = 0;

  /// Find the lookup table that corresponds to the given Clang module.
  ///
  /// \param clangModule The module, or null to indicate that we're talking
  /// about the directly-parsed headers.
  virtual SwiftLookupTable *
  findLookupTable(const clang::Module *clangModule) = 0;

  /// Returns the module \p Node comes from, or \c nullptr if \p Node does not
  /// have a valid owning module.
  ///
  /// Note that \p Node cannot itself be a clang::Module.
  virtual const clang::Module *getClangOwningModule(ClangNode Node) const = 0;

  virtual DeclName
  importName(const clang::NamedDecl *D,
             clang::DeclarationName givenName = clang::DeclarationName()) = 0;

  /// Determine the effective Clang context for the given Swift nominal type.
  virtual EffectiveClangContext getEffectiveClangContext(
      const NominalTypeDecl *nominal) = 0;

  virtual const clang::TypedefType *
  getTypeDefForCXXCFOptionsDefinition(const clang::Decl *candidateDecl) = 0;

  virtual SourceLoc importSourceLocation(clang::SourceLocation loc) = 0;

  /// Just like Decl::getClangNode() except we look through to the 'Code'
  /// enum of an error wrapper struct.
  virtual ClangNode getEffectiveClangNode(const Decl *decl) const = 0;
};

/// Describes a C++ template instantiation error.
struct TemplateInstantiationError {
  /// Generic types that could not be converted to QualTypes using the
  /// ClangTypeConverter.
  SmallVector<Type, 4> failedTypes;
};

} // namespace swift

#endif // LLVM_SWIFT_AST_CLANG_MODULE_LOADER_H
