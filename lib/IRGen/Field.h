//===--- Field.h - Abstract stored field ------------------------*- C++ -*-===//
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
//  This file provides an abstraction for some sort of stored field
//  in a type.
//
//===----------------------------------------------------------------------===//

#ifndef SWIFT_IRGEN_FIELD_H
#define SWIFT_IRGEN_FIELD_H

#include "swift/AST/Decl.h"
#include "swift/AST/Type.h"
#include "llvm/Support/ErrorHandling.h"

#include <cstdint>

namespace swift {
class SILType;
class TypeExpansionContext;

namespace irgen {
class IRGenModule;

/// Return the number of fields that will be visited by forEachField,
/// which determines a number of things in the ABI, including the length
/// of the field vector in the type metadata.
///
/// Generally this is the length of the stored properties, but 
/// root default actors have an implicit field for their default-actor
/// storage, and there may also be missing members.
///
/// Even if you're sure that you're in a case where only the stored
/// properties are needed, calling this (and forEachField) instead of
/// directly accessing the stored properties is good practice.
unsigned getNumFields(const NominalTypeDecl *type);

struct Field {
public:
  enum Kind : uint8_t {
    Var,
    MissingMember,
    DefaultActorStorage,
    NonDefaultDistributedActorStorage,
    HiddenMember,
  };

private:
  Kind kind;
  union {
    VarDecl *var;
    MissingMemberDecl *missingMember;
    Type memberType;
  };

public:
  Field(VarDecl *decl) : kind(Var), var(decl) { assert(decl); }
  Field(MissingMemberDecl *decl) : kind(MissingMember), missingMember(decl) {
    assert(decl);
  }
  Field(Kind kind) : kind(kind), var(nullptr) {
    assert(kind == DefaultActorStorage ||
           kind == NonDefaultDistributedActorStorage);
  }

  /// A declaration-less field type, resolved in the enclosing generic context
  /// but not yet lowered. May be empty when restoring serialized TypeInfo.
  explicit Field(Type type) : kind(HiddenMember), memberType(type) {}

  Kind getKind() const { return kind; }
  VarDecl *getVarDecl() const {
    assert(kind == Var);
    return var;
  }
  MissingMemberDecl *getMissingMemberDecl() const {
    assert(kind == MissingMember);
    return missingMember;
  }

  /// Whether the field comes from a real declaration or actor storage.
  bool isConcrete() const {
    return kind != MissingMember && kind != HiddenMember;
  }

  /// Return the lowered type of this field.
  SILType getType(IRGenModule &IGM, SILType baseType) const;
  SILType getType(IRGenModule &IGM, SILType baseType,
                  TypeExpansionContext context) const;

  /// Return the interface type of this concrete field.
  Type getInterfaceType(IRGenModule &IGM) const;

  /// Return the nam eof this concrete field.
  llvm::StringRef getName() const;

  /// Return the declaration context of a non-artificial field.
  DeclContext *getDeclContext() const;

  bool operator==(Field other) const {
    if (kind != other.kind)
      return false;
    switch (kind) {
    case Var:
      return var == other.var;
    case MissingMember:
      return missingMember == other.missingMember;
    case DefaultActorStorage:
    case NonDefaultDistributedActorStorage:
      return true;
    case HiddenMember:
      llvm_unreachable("cannot compare hidden fields without slot identity");
    }
    llvm_unreachable("bad field kind");
  }
  bool operator!=(Field other) const { return !(*this == other); }
};

// Don't export private C++ fields that were imported as private Swift fields.
// The type of a private field might not have all the type witness operations
// that Swift requires, for instance, `std::unique_ptr<IncompleteType>` would
// not have a destructor.
bool isExportableField(Field field);

/// Iterate all the fields of the given struct or class type, including
/// any implicit fields that might be accounted for in
/// getFieldVectorLength.
void forEachField(IRGenModule &IGM, const NominalTypeDecl *typeDecl,
                  llvm::function_ref<void(Field field)> fn);

unsigned countExportableFields(IRGenModule &IGM, const NominalTypeDecl *type);

} // end namespace irgen
} // end namespace swift

#endif
