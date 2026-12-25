//===--- ClangImporterRequests.h - Clang Importer Requests ------*- C++ -*-===//
//
// This source file is part of the Swift.org open source project
//
// Copyright (c) 2021 Apple Inc. and the Swift project authors
// Licensed under Apache License v2.0 with Runtime Library Exception
//
// See https://swift.org/LICENSE.txt for license information
// See https://swift.org/CONTRIBUTORS.txt for the list of Swift project authors
//
//===----------------------------------------------------------------------===//
//
//  This file defines clang-importer requests.
//
//===----------------------------------------------------------------------===//
#ifndef SWIFT_CLANG_IMPORTER_REQUESTS_H
#define SWIFT_CLANG_IMPORTER_REQUESTS_H

#include "swift/AST/ASTTypeIDs.h"
#include "swift/AST/Decl.h"
#include "swift/AST/EvaluatorDependencies.h"
#include "swift/AST/Identifier.h"
#include "swift/AST/NameLookup.h"
#include "swift/AST/SimpleRequest.h"
#include "swift/Basic/Statistic.h"
#include "swift/ClangImporter/ClangImporter.h"
#include "clang/AST/DeclCXX.h"
#include "clang/AST/Type.h"
#include "clang/Basic/Specifiers.h"
#include "llvm/ADT/ArrayRef.h"
#include "llvm/ADT/Hashing.h"
#include "llvm/ADT/PointerIntPair.h"
#include "llvm/ADT/TinyPtrVector.h"

namespace swift {
class Decl;
class DeclName;
class EnumDecl;
enum class ExplicitSafety;

/// The input type for a namespace member lookup request.
struct CXXNamespaceMemberLookupDescriptor final {
  EnumDecl *namespaceDecl;
  DeclName name;

  CXXNamespaceMemberLookupDescriptor(EnumDecl *namespaceDecl, DeclName name)
      : namespaceDecl(namespaceDecl), name(name) {
    ASSERT(isa<clang::NamespaceDecl>(namespaceDecl->getClangDecl()));
  }

  friend llvm::hash_code
  hash_value(const CXXNamespaceMemberLookupDescriptor &desc) {
    return llvm::hash_combine(desc.name, desc.namespaceDecl);
  }

  friend bool operator==(const CXXNamespaceMemberLookupDescriptor &lhs,
                         const CXXNamespaceMemberLookupDescriptor &rhs) {
    return lhs.name == rhs.name && lhs.namespaceDecl == rhs.namespaceDecl;
  }

  friend bool operator!=(const CXXNamespaceMemberLookupDescriptor &lhs,
                         const CXXNamespaceMemberLookupDescriptor &rhs) {
    return !(lhs == rhs);
  }
};

void simple_display(llvm::raw_ostream &out,
                    const CXXNamespaceMemberLookupDescriptor &desc);
SourceLoc
extractNearestSourceLoc(const CXXNamespaceMemberLookupDescriptor &desc);

/// Find a named member inside of the given Clang namespace.
class CXXNamespaceMemberLookup
    : public SimpleRequest<CXXNamespaceMemberLookup,
                           TinyPtrVector<ValueDecl *>(
                               CXXNamespaceMemberLookupDescriptor),
                           RequestFlags::Uncached> {
public:
  using SimpleRequest::SimpleRequest;

private:
  friend SimpleRequest;

  // Evaluation.
  TinyPtrVector<ValueDecl *>
  evaluate(Evaluator &evaluator, CXXNamespaceMemberLookupDescriptor desc) const;
};

/// The input type for a record member lookup request.
///
/// These lookups may be requested recursively in the case of inheritance,
/// for which we separately keep track of the derived class where we started
/// looking (startDecl) and the access level for the current inheritance.
struct ClangRecordMemberLookupDescriptor final {
  NominalTypeDecl *recordDecl;     // Where we are currently looking
  NominalTypeDecl *inheritingDecl; // Where we started looking from
  DeclName name;                   // What we are looking for
  ClangInheritanceInfo inheritance;

  ClangRecordMemberLookupDescriptor(NominalTypeDecl *recordDecl, DeclName name)
      : recordDecl(recordDecl), inheritingDecl(recordDecl), name(name),
        inheritance() {
    assert(isa<clang::RecordDecl>(recordDecl->getClangDecl()));
  }

  friend llvm::hash_code
  hash_value(const ClangRecordMemberLookupDescriptor &desc) {
    return llvm::hash_combine(desc.name, desc.recordDecl, desc.inheritingDecl,
                              desc.inheritance);
  }

  friend bool operator==(const ClangRecordMemberLookupDescriptor &lhs,
                         const ClangRecordMemberLookupDescriptor &rhs) {
    return lhs.name == rhs.name && lhs.recordDecl == rhs.recordDecl &&
           lhs.inheritingDecl == rhs.inheritingDecl &&
           lhs.inheritance == rhs.inheritance;
  }

  friend bool operator!=(const ClangRecordMemberLookupDescriptor &lhs,
                         const ClangRecordMemberLookupDescriptor &rhs) {
    return !(lhs == rhs);
  }

private:
  friend class ClangRecordMemberLookup;

  // This private constructor should only be used in ClangRecordMemberLookup,
  // for recursively traversing base classes that inheritingDecl inherites from.
  ClangRecordMemberLookupDescriptor(NominalTypeDecl *recordDecl, DeclName name,
                                    NominalTypeDecl *inheritingDecl,
                                    ClangInheritanceInfo inheritance)
      : recordDecl(recordDecl), inheritingDecl(inheritingDecl), name(name),
        inheritance(inheritance) {
    assert(isa<clang::RecordDecl>(recordDecl->getClangDecl()));
    assert(isa<clang::CXXRecordDecl>(inheritingDecl->getClangDecl()));
    assert(inheritance.isInheriting() &&
           "recursive calls should indicate inheritance");
    assert(recordDecl != inheritingDecl &&
           "recursive calls should lookup elsewhere");
  }
};

void simple_display(llvm::raw_ostream &out,
                    const ClangRecordMemberLookupDescriptor &desc);
SourceLoc
extractNearestSourceLoc(const ClangRecordMemberLookupDescriptor &desc);

/// Find a named member inside of the given Clang record.
class ClangRecordMemberLookup
    : public SimpleRequest<ClangRecordMemberLookup,
                           TinyPtrVector<ValueDecl *>(
                               ClangRecordMemberLookupDescriptor),
                           RequestFlags::Uncached> {
public:
  using SimpleRequest::SimpleRequest;

private:
  friend SimpleRequest;

  // Evaluation.
  TinyPtrVector<ValueDecl *>
  evaluate(Evaluator &evaluator, ClangRecordMemberLookupDescriptor desc) const;
};

/// The input type for a clang category lookup request.
struct ClangCategoryLookupDescriptor final {
  const ClassDecl *classDecl;
  Identifier categoryName;

  ClangCategoryLookupDescriptor(const ClassDecl *classDecl,
                                Identifier categoryName)
      : classDecl(classDecl), categoryName(categoryName) {}

  friend llvm::hash_code hash_value(const ClangCategoryLookupDescriptor &desc) {
    return llvm::hash_combine(desc.classDecl, desc.categoryName);
  }

  friend bool operator==(const ClangCategoryLookupDescriptor &lhs,
                         const ClangCategoryLookupDescriptor &rhs) {
    return lhs.classDecl == rhs.classDecl
               && lhs.categoryName == rhs.categoryName;
  }

  friend bool operator!=(const ClangCategoryLookupDescriptor &lhs,
                         const ClangCategoryLookupDescriptor &rhs) {
    return !(lhs == rhs);
  }
};

void simple_display(llvm::raw_ostream &out,
                    const ClangCategoryLookupDescriptor &desc);
SourceLoc extractNearestSourceLoc(const ClangCategoryLookupDescriptor &desc);

/// Given a Swift class, find the imported Swift decl(s) representing the
/// \c \@interface with the given category name. An empty \c categoryName
/// represents the main interface for the class.
///
/// That is, this request will return one of:
///
/// \li a single \c swift::ExtensionDecl backed by a \c clang::ObjCCategoryDecl
/// \li a \c swift::ClassDecl backed by a \c clang::ObjCInterfaceDecl, plus
///     zero or more \c swift::ExtensionDecl s backed by 
///     \c clang::ObjCCategoryDecl s (representing ObjC class extensions).
/// \li an empty list if the class is not imported from Clang or it does not
///     have a category by that name.
class ClangCategoryLookupRequest
    : public SimpleRequest<ClangCategoryLookupRequest,
                           TinyPtrVector<Decl *>(ClangCategoryLookupDescriptor),
                           RequestFlags::Uncached> {
public:
  using SimpleRequest::SimpleRequest;

private:
  friend SimpleRequest;

  // Evaluation.
 TinyPtrVector<Decl *> evaluate(Evaluator &evaluator,
                                ClangCategoryLookupDescriptor desc) const;
};

/// Links an \c \@_objcImplementation decl to the imported declaration(s) that
/// it implements.
///
/// There is usually a 1:1 correspondence between interfaces and
/// implementations, except that a class's main implementation implements
/// both its main interface and any class extension interfaces. In this
/// situation, the main class is always the first decl in \c interfaceDecls.
struct ObjCInterfaceAndImplementation final {
  llvm::TinyPtrVector<Decl *> interfaceDecls;
  Decl *implementationDecl;

  ObjCInterfaceAndImplementation(llvm::TinyPtrVector<Decl *> interfaceDecls,
                                 Decl *implementationDecl)
      : interfaceDecls(interfaceDecls), implementationDecl(implementationDecl)
  {
    assert(!interfaceDecls.empty() && implementationDecl &&
           "interface and implementation are both non-null");
  }

  ObjCInterfaceAndImplementation()
      : interfaceDecls(), implementationDecl(nullptr) {}

  bool empty() const {
    return interfaceDecls.empty();
  }

  friend llvm::hash_code
  hash_value(const ObjCInterfaceAndImplementation &pair) {
    return hash_combine(llvm::hash_combine_range(pair.interfaceDecls.begin(),
                                                 pair.interfaceDecls.end()),
                        pair.implementationDecl);
  }

  friend bool operator==(const ObjCInterfaceAndImplementation &lhs,
                         const ObjCInterfaceAndImplementation &rhs) {
    return lhs.interfaceDecls == rhs.interfaceDecls
               && lhs.implementationDecl == rhs.implementationDecl;
  }

  friend bool operator!=(const ObjCInterfaceAndImplementation &lhs,
                         const ObjCInterfaceAndImplementation &rhs) {
    return !(lhs == rhs);
  }
};

void simple_display(llvm::raw_ostream &out,
                    const ObjCInterfaceAndImplementation &desc);
SourceLoc extractNearestSourceLoc(const ObjCInterfaceAndImplementation &desc);

/// Given a \c Decl , determine if it is an implementation with separate
/// interfaces imported from ObjC (or vice versa) and if so, return all of the
/// declarations involved in this relationship. Otherwise return an empty value.
///
/// We perform this lookup in both directions using a single request because
/// we want to cache the relationship on both sides to avoid duplicating work.
class ObjCInterfaceAndImplementationRequest
    : public SimpleRequest<ObjCInterfaceAndImplementationRequest,
                           ObjCInterfaceAndImplementation(Decl *),
                           RequestFlags::SeparatelyCached> {
public:
  using SimpleRequest::SimpleRequest;

private:
  friend SimpleRequest;

  // Evaluation.
  ObjCInterfaceAndImplementation
  evaluate(Evaluator &evaluator, Decl *decl) const;

 public:
   // Separate caching.
   bool isCached() const { return true; }
   std::optional<ObjCInterfaceAndImplementation> getCachedResult() const;
   void cacheResult(ObjCInterfaceAndImplementation value) const;
};

/// Information describing a possible foreign reference type, produced by the
/// analysis performed by a ForeignReferenceTypeInfoRequest.
///
/// This information incorporates several independent dimensions for "foreign
/// reference typedness," including the notion of an "invalid" foreign reference
/// type that can result from, say, a derived type inheriting from multiple FRT
/// bases (invalid due to ambiguous retain/release functions).
///
/// For valid shared reference types, this info also tracks the "canonical"
/// FRT base which signifies which retain/release functions are to be used.
class ForeignReferenceTypeInfo {
  enum Flag {
    /// This type has (or inherits) valid reference type attributes, if any
    FlagIsValid = 1 << 0,
    /// This type is a foreign reference type
    FlagIsRef = 1 << 1,
    /// This reference type is immortal (has no custom retain/release)
    FlagIsImmortal = 1 << 2,
    /// This is libkern's OSMetaClassBase or one of its subclasses
    FlagIsLibkernObject = 1 << 3,
  };

  static constexpr unsigned NumBaseAndFlagsBits = 3;
  static constexpr unsigned NumSuperclassAndFlagsBits = 1;
  static constexpr unsigned BaseAndFlagsMask =
      llvm::maskTrailingOnes<unsigned>(NumBaseAndFlagsBits);

  llvm::PointerIntPair<const clang::RecordDecl *, NumBaseAndFlagsBits>
      BaseAndFlags;

  llvm::PointerIntPair<const clang::CXXRecordDecl *, NumSuperclassAndFlagsBits>
      SuperclassAndFlags;

  unsigned getFlags() const {
    return BaseAndFlags.getInt() |
           (SuperclassAndFlags.getInt() << NumBaseAndFlagsBits);
  }

  void setFlags(unsigned flags) {
    BaseAndFlags.setInt(flags & BaseAndFlagsMask);
    SuperclassAndFlags.setInt(flags >> NumBaseAndFlagsBits);
  }

  ForeignReferenceTypeInfo(const clang::RecordDecl *decl,
                           const clang::CXXRecordDecl *primarySuperclass,
                           bool isValid, bool isRef, bool isImmortal,
                           bool isLibkernObject = false)
      : BaseAndFlags{decl}, SuperclassAndFlags{primarySuperclass} {
    unsigned int flags = 0;
    flags |= isValid ? FlagIsValid : 0;
    flags |= isRef ? FlagIsRef : 0;
    flags |= isImmortal ? FlagIsImmortal : 0;
    flags |= isLibkernObject ? FlagIsLibkernObject : 0;
    setFlags(flags);
  }

public:
  /// Not a reference type, not valid
  ForeignReferenceTypeInfo() : BaseAndFlags{nullptr, 0} {}

  /// Not a reference type
  static ForeignReferenceTypeInfo Value(bool isValid = true) {
    return {nullptr, nullptr, isValid, /*isRef=*/false, /*isImmortal=*/false};
  }

  /// A shared reference type using the retain/release functions from \a decl.
  static ForeignReferenceTypeInfo
  Shared(const clang::RecordDecl *decl,
         const clang::CXXRecordDecl *primarySuperclass, bool isLibkernObject,
         bool isValid = true) {
    ASSERT(decl && "shared reference must have a non-null base decl");
    return {decl,
            primarySuperclass,
            isValid,
            /*isRef=*/true,
            /*isImmortal=*/false,
            isLibkernObject};
  }

  /// An immortal reference type, which has no custom retain/release. \a decl
  /// is the base that carries the immortal annotation.
  static ForeignReferenceTypeInfo
  Immortal(const clang::RecordDecl *decl,
           const clang::CXXRecordDecl *primarySuperclass, bool isValid = true) {
    ASSERT(decl && "immortal reference must have a non-null base decl");
    return {decl, primarySuperclass, isValid, /*isRef=*/true,
            /*isImmortal=*/true};
  }

  /// The base decl that is annotated with the retain/release functions that
  /// this reference type uses (or the base carrying the immortal annotation).
  ///
  /// If this is an invalid reference type, this returns an arbitrary FRT base
  /// (there may be multiple FRT bases that cause this to be invalid due to
  /// ambiguity about which retain/release values to use).
  ///
  /// Returns \c nullptr for non-reference (value) types.
  const clang::RecordDecl *getDecl() const { return BaseAndFlags.getPointer(); }

  /// All of its (and its bases') foreign reference type attributes (if any)
  /// are valid.
  ///
  /// This is independent of whether this foreign type should be actually be
  /// imported with reference semantics.
  bool isValid() const { return getFlags() & FlagIsValid; }

  /// Whether this type or its bases have attributes that ask for it to be
  /// imported as a reference type.
  ///
  /// This is independent of whether those attributes are actually valid.
  bool isReference() const { return getFlags() & FlagIsRef; }

  /// Whether this is an immortal reference type: a reference type with no
  /// custom retain/release operations (all of its ops are "immortal").
  bool isImmortal() const { return getFlags() & FlagIsImmortal; }

  /// Whether this is libkern's OSMetaClassBase or one of its subclasses, which
  /// follow libkern's ownership convention for returned objects.
  bool isLibkernObject() const { return getFlags() & FlagIsLibkernObject; }

  /// The single FRT base that is the primary (first) direct base of this
  /// type, suitable for use as the Swift superclass. Returns nullptr if there
  /// is no single primary FRT base (e.g., multiple FRT bases, or the FRT
  /// base is not the first direct base).
  const clang::CXXRecordDecl *getPrimarySuperclass() const {
    return SuperclassAndFlags.getPointer();
  }
};

struct ForeignReferenceTypeInfoDescriptor {
  const clang::RecordDecl *decl;

  ForeignReferenceTypeInfoDescriptor(const clang::RecordDecl *decl)
      : decl{decl} {}

  friend llvm::hash_code
  hash_value(const ForeignReferenceTypeInfoDescriptor &desc) {
    return llvm::hash_combine(desc.decl);
  }

  friend bool operator==(const ForeignReferenceTypeInfoDescriptor &lhs,
                         const ForeignReferenceTypeInfoDescriptor &rhs) {
    return lhs.decl == rhs.decl;
  }

  friend bool operator!=(const ForeignReferenceTypeInfoDescriptor &lhs,
                         const ForeignReferenceTypeInfoDescriptor &rhs) {
    return !(lhs == rhs);
  }
};

void simple_display(llvm::raw_ostream &out,
                    const ForeignReferenceTypeInfoDescriptor &desc);
SourceLoc
extractNearestSourceLoc(const ForeignReferenceTypeInfoDescriptor &desc);

class ForeignReferenceTypeInfoRequest
    : public SimpleRequest<ForeignReferenceTypeInfoRequest,
                           ForeignReferenceTypeInfo(
                               ForeignReferenceTypeInfoDescriptor),
                           RequestFlags::Cached> {
public:
  using SimpleRequest::SimpleRequest;

  bool isCached() const { return true; }

  SourceLoc getNearestLoc() const { return SourceLoc(); }

private:
  friend SimpleRequest;

  ForeignReferenceTypeInfo evaluate(Evaluator &evaluator,
                                    ForeignReferenceTypeInfoDescriptor) const;
};

enum class CxxRecordSemanticsKind {
  Value,
  Reference,
  Iterator,
  // A C++ record that represents a Swift class type exposed to C++ from Swift.
  SwiftClassType
};

struct CxxRecordSemanticsDescriptor final {
  const clang::RecordDecl *decl;
  ASTContext &ctx;

  CxxRecordSemanticsDescriptor(const clang::RecordDecl *decl, ASTContext &ctx)
      : decl(decl), ctx(ctx) {}

  friend llvm::hash_code hash_value(const CxxRecordSemanticsDescriptor &desc) {
    return llvm::hash_combine(desc.decl);
  }

  friend bool operator==(const CxxRecordSemanticsDescriptor &lhs,
                         const CxxRecordSemanticsDescriptor &rhs) {
    return lhs.decl == rhs.decl;
  }

  friend bool operator!=(const CxxRecordSemanticsDescriptor &lhs,
                         const CxxRecordSemanticsDescriptor &rhs) {
    return !(lhs == rhs);
  }
};

void simple_display(llvm::raw_ostream &out, CxxRecordSemanticsDescriptor desc);
SourceLoc extractNearestSourceLoc(CxxRecordSemanticsDescriptor desc);

/// What pattern does this C++ API fit? Uses attributes such as
/// import_owned and import_reference to determine the pattern.
///
/// Do not evaluate this request before importing has started. For example, it
/// is OK to invoke this request when importing a decl, but it is not OK to
/// evaluate this request when importing names. This is because when importing
/// names, Clang sema has not yet defined implicit special members, so the
/// results will be flakey/incorrect.
class CxxRecordSemantics
    : public SimpleRequest<CxxRecordSemantics,
                           CxxRecordSemanticsKind(CxxRecordSemanticsDescriptor),
                           RequestFlags::Uncached> {
public:
  using SimpleRequest::SimpleRequest;

  // Source location
  SourceLoc getNearestLoc() const { return SourceLoc(); }

private:
  friend SimpleRequest;

  // Evaluation.
  CxxRecordSemanticsKind evaluate(Evaluator &evaluator,
                                  CxxRecordSemanticsDescriptor) const;
};

/// Does this C++ record represent a Swift type.
class CxxRecordAsSwiftType
    : public SimpleRequest<CxxRecordAsSwiftType,
                           ValueDecl *(CxxRecordSemanticsDescriptor),
                           RequestFlags::Uncached> {
public:
  using SimpleRequest::SimpleRequest;

  // Source location
  SourceLoc getNearestLoc() const { return SourceLoc(); }

private:
  friend SimpleRequest;

  ValueDecl *evaluate(Evaluator &evaluator, CxxRecordSemanticsDescriptor) const;
};

enum class CxxEscapability { Escapable, NonEscapable, Unknown };

struct EscapabilityLookupDescriptor final {
  const clang::Type *type;
  ClangImporter::Implementation *impl;

  friend llvm::hash_code hash_value(const EscapabilityLookupDescriptor &desc) {
    return llvm::hash_combine(desc.type);
  }

  friend bool operator==(const EscapabilityLookupDescriptor &lhs,
                         const EscapabilityLookupDescriptor &rhs) {
    return lhs.type == rhs.type;
  }

  friend bool operator!=(const EscapabilityLookupDescriptor &lhs,
                         const EscapabilityLookupDescriptor &rhs) {
    return !(lhs == rhs);
  }
};

class ClangTypeEscapability
    : public SimpleRequest<ClangTypeEscapability,
                           CxxEscapability(EscapabilityLookupDescriptor),
                           RequestFlags::Cached> {
public:
  using SimpleRequest::SimpleRequest;

  bool isCached() const { return true; }

private:
  friend SimpleRequest;

  CxxEscapability evaluate(Evaluator &evaluator,
                           EscapabilityLookupDescriptor desc) const;
};

void simple_display(llvm::raw_ostream &out, EscapabilityLookupDescriptor desc);
SourceLoc extractNearestSourceLoc(EscapabilityLookupDescriptor desc);

/// Whether a value of a C/C++ type is safe to access concurrently.
enum class CxxSendability { Sendable, NonSendable, Unknown };

struct CxxSendabilityDescriptor final {
  const clang::RecordDecl *decl;

  friend llvm::hash_code hash_value(const CxxSendabilityDescriptor &desc) {
    return llvm::hash_combine(desc.decl);
  }

  friend bool operator==(const CxxSendabilityDescriptor &lhs,
                         const CxxSendabilityDescriptor &rhs) {
    return lhs.decl == rhs.decl;
  }

  friend bool operator!=(const CxxSendabilityDescriptor &lhs,
                         const CxxSendabilityDescriptor &rhs) {
    return !(lhs == rhs);
  }
};

/// Computes whether a Clang record is sendable. Like Swift's implicit
/// Sendable inference for structs, a record is \c Sendable if all of its bases
/// and stored fields are, and \c NonSendable if any of them is not.
class ClangTypeSendability
    : public SimpleRequest<ClangTypeSendability,
                           CxxSendability(CxxSendabilityDescriptor),
                           RequestFlags::Cached> {
public:
  using SimpleRequest::SimpleRequest;

  bool isCached() const { return true; }

private:
  friend SimpleRequest;

  CxxSendability evaluate(Evaluator &evaluator,
                          CxxSendabilityDescriptor desc) const;
};

void simple_display(llvm::raw_ostream &out, CxxSendabilityDescriptor desc);
SourceLoc extractNearestSourceLoc(CxxSendabilityDescriptor desc);

// Swift value semantics of C++ types
// These are usually equivalent, with the exception of references.
// When a reference type is copied, the pointer’s value is copied rather than
// the object’s storage. This means reference types can be imported as
// copyable to Swift, even when they are non-copyable in C++.
enum class CxxValueSemanticsKind { Unknown, Copyable, MoveOnly };

struct CxxValueSemanticsDescriptor final {
  const clang::Type *type;

  friend llvm::hash_code hash_value(const CxxValueSemanticsDescriptor &desc) {
    return llvm::hash_combine(desc.type);
  }

  friend bool operator==(const CxxValueSemanticsDescriptor &lhs,
                         const CxxValueSemanticsDescriptor &rhs) {
    return lhs.type == rhs.type;
  }

  friend bool operator!=(const CxxValueSemanticsDescriptor &lhs,
                         const CxxValueSemanticsDescriptor &rhs) {
    return !(lhs == rhs);
  }
};

class CxxValueSemantics
    : public SimpleRequest<CxxValueSemantics,
                           CxxValueSemanticsKind(
                               CxxValueSemanticsDescriptor),
                           RequestFlags::Cached> {
public:
  using SimpleRequest::SimpleRequest;

  bool isCached() const { return true; }

private:
  friend SimpleRequest;

  CxxValueSemanticsKind evaluate(Evaluator &evaluator,
                                 CxxValueSemanticsDescriptor desc) const;
};

void simple_display(llvm::raw_ostream &out, CxxValueSemanticsDescriptor desc);
SourceLoc extractNearestSourceLoc(CxxValueSemanticsDescriptor desc);

struct ClangDeclExplicitSafetyDescriptor final {
  const clang::Decl *decl;
  bool isClass;

  ClangDeclExplicitSafetyDescriptor(const clang::Decl *decl, bool isClass)
      : decl(decl), isClass(isClass) {}

  friend llvm::hash_code
  hash_value(const ClangDeclExplicitSafetyDescriptor &desc) {
    return llvm::hash_combine(desc.decl, desc.isClass);
  }

  friend bool operator==(const ClangDeclExplicitSafetyDescriptor &lhs,
                         const ClangDeclExplicitSafetyDescriptor &rhs) {
    return lhs.decl == rhs.decl && lhs.isClass == rhs.isClass;
  }

  friend bool operator!=(const ClangDeclExplicitSafetyDescriptor &lhs,
                         const ClangDeclExplicitSafetyDescriptor &rhs) {
    return !(lhs == rhs);
  }
};

void simple_display(llvm::raw_ostream &out,
                    ClangDeclExplicitSafetyDescriptor desc);
SourceLoc extractNearestSourceLoc(ClangDeclExplicitSafetyDescriptor desc);

/// Determine the safety of the given Clang declaration.
class ClangDeclExplicitSafety
    : public SimpleRequest<ClangDeclExplicitSafety,
                           ExplicitSafety(ClangDeclExplicitSafetyDescriptor),
                           RequestFlags::Cached> {
public:
  using SimpleRequest::SimpleRequest;

  // Source location
  SourceLoc getNearestLoc() const { return SourceLoc(); }
  bool isCached() const;

private:
  friend SimpleRequest;

  // Evaluation.
  ExplicitSafety evaluate(Evaluator &evaluator,
                          ClangDeclExplicitSafetyDescriptor desc) const;
};

/// Input type for requests that act upon a (defined) C++ record decl.
struct CxxRecordDeclDescriptor final {
  const clang::CXXRecordDecl *decl;
  clang::Sema &sema;

  CxxRecordDeclDescriptor(const clang::CXXRecordDecl *decl, clang::Sema &sema)
      : decl(decl), sema(sema) {
    ASSERT(decl->hasDefinition());
  }

  friend llvm::hash_code
  hash_value(const CxxRecordDeclDescriptor &desc) {
    return llvm::hash_combine(desc.decl);
  }

  friend bool operator==(const CxxRecordDeclDescriptor &lhs,
                         const CxxRecordDeclDescriptor &rhs) {
    return lhs.decl == rhs.decl;
  }

  friend bool operator!=(const CxxRecordDeclDescriptor &lhs,
                         const CxxRecordDeclDescriptor &rhs) {
    return !(lhs == rhs);
  }
};

void simple_display(llvm::raw_ostream &out,
                    const CxxRecordDeclDescriptor &desc);
SourceLoc
extractNearestSourceLoc(const CxxRecordDeclDescriptor &desc);

class CxxIteratorInfoRequest
    : public SimpleRequest<CxxIteratorInfoRequest,
                           std::optional<importer::CxxIteratorCategory>(
                               CxxRecordDeclDescriptor),
                           RequestFlags::Cached> {
public:
  using SimpleRequest::SimpleRequest;
  bool isCached() const { return true; }

private:
  friend SimpleRequest;

  std::optional<importer::CxxIteratorCategory>
  evaluate(Evaluator &evaluator, CxxRecordDeclDescriptor desc) const;
};

/// The declaration that a safe `@c @implementation` of an imported function
/// must match: its name, its parameters with their types and specifiers, and
/// its result type. It has no body, and its `DeclContext` is the imported
/// function's, but it isn't added as a member of it, so name lookup never finds
/// it. Null if the imported function has no safe signature.
class ExpectedSafeFFImplDeclRequest
    : public SimpleRequest<ExpectedSafeFFImplDeclRequest,
                           FuncDecl *(const AbstractFunctionDecl *),
                           RequestFlags::Cached> {
public:
  using SimpleRequest::SimpleRequest;
  bool isCached() const { return true; }

private:
  friend SimpleRequest;

  FuncDecl *evaluate(Evaluator &evaluator,
                     const AbstractFunctionDecl *imported) const;
};

#define SWIFT_TYPEID_ZONE ClangImporter
#define SWIFT_TYPEID_HEADER "swift/ClangImporter/ClangImporterTypeIDZone.def"
#include "swift/Basic/DefineTypeIDZone.h"
#undef SWIFT_TYPEID_ZONE
#undef SWIFT_TYPEID_HEADER

// Set up reporting of evaluated and cache-hit requests.
template <typename Request>
void reportEvaluatedRequest(UnifiedStatsReporter &stats,
                            const Request &request);
template <typename Request>
void reportCachedRequest(UnifiedStatsReporter &stats, const Request &request);

#define SWIFT_REQUEST(Zone, RequestType, Sig, Caching, LocOptions)             \
  template <>                                                                  \
  inline void reportEvaluatedRequest(UnifiedStatsReporter &stats,              \
                                     const RequestType &request) {             \
    ++stats.getFrontendCounters().RequestType;                                 \
  }                                                                            \
  template <>                                                                  \
  inline void reportCachedRequest(UnifiedStatsReporter &stats,                 \
                                  const RequestType &request) {                \
    ++stats.getFrontendCounters().RequestType##CacheHit;                       \
  }
#include "swift/ClangImporter/ClangImporterTypeIDZone.def"
#undef SWIFT_REQUEST

} // end namespace swift

#endif // SWIFT_CLANG_IMPORTER_REQUESTS_H

