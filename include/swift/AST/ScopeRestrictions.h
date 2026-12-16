//===--- ScopeRestrictions.h - Scopes referenced from types -----*- C++ -*-===//
//
// This source file is part of the Swift.org open source project
//
// Copyright (c) 2026 Apple Inc. and the Swift project authors
// Licensed under Apache License v2.0 with Runtime Library Exception
//
// See https://swift.org/LICENSE.txt for license information
// See https://swift.org/CONTRIBUTORS.txt for the list of Swift project authors
//
//===----------------------------------------------------------------------===//
//
// Defines types to represent scopes during parsing and in the AST.
//
//===----------------------------------------------------------------------===//

#ifndef SWIFT_AST_SCOPERESTRICTIONS_H
#define SWIFT_AST_SCOPERESTRICTIONS_H

#include "swift/AST/Identifier.h"
#include "swift/AST/RecursiveTypeProperties.h"
#include "swift/Basic/Assertions.h"
#include "swift/Basic/Debug.h"
#include "swift/Basic/Located.h"
#include "swift/Basic/SourceLoc.h"
#include "llvm/ADT/FoldingSet.h"
#include "llvm/ADT/PointerIntPair.h"
#include "llvm/ADT/SmallVector.h"
#include "llvm/Support/TrailingObjects.h"
#include "llvm/ADT/bit.h"
#include "llvm/Support/MathExtras.h"
#include <cstdint>
#include <type_traits>

namespace swift {

class AnyFunctionType;
class ASTContext;
class DeclContext;
class Type;

/// Wrapper for `Identifier`s which syntactically refer to scopes to reduce risk
/// of confusion / implementation bugs.
class ScopeName {
  Identifier Name;

public:
  explicit ScopeName(Identifier name) : Name(name) {}

  Identifier getIdentifier() const { return Name; }

  friend bool operator==(ScopeName lhs, ScopeName rhs) {
    return lhs.Name == rhs.Name;
  }
  friend bool operator!=(ScopeName lhs, ScopeName rhs) { return !(lhs == rhs); }
};

/// A scope as written, e.g. `&a`, `self`, or `immortal`, before resolution.
class ScopeRepr {
public:
  enum class Kind : uint8_t {
    /// A scope by name, e.g. `a`.
    ScopeName,
    /// The access of a value, e.g. `&a`.
    AccessedValue,
    /// `self`
    Self,
    /// `&self`
    AccessedSelf,
    /// `immortal`
    Immortal,
  };

private:
  /// The name (null unless the kind is `ScopeName` or `AccessedValue`) and the
  /// kind.
  llvm::PointerIntPair<Identifier, 3, Kind> Storage;
  SourceLoc Loc;

  ScopeRepr(Kind kind, Identifier name, SourceLoc loc)
      : Storage(name, kind), Loc(loc) {}

public:
  /// Create a scope that refers to a name, e.g. `a`
  static ScopeRepr forScopeName(Located<ScopeName> name) {
    return {Kind::ScopeName, name.Item.getIdentifier(), name.Loc};
  }

  /// Create a scope that describes the access of a value, e.g. `&a`
  static ScopeRepr forAccessedValue(Located<Identifier> name) {
    return {Kind::AccessedValue, name.Item, name.Loc};
  }

  static ScopeRepr forSelf(SourceLoc selfLoc, bool isAccess) {
    return {isAccess ? Kind::AccessedSelf : Kind::Self, Identifier(), selfLoc};
  }

  static ScopeRepr forImmortal(SourceLoc immortalLoc) {
    return {Kind::Immortal, Identifier(), immortalLoc};
  }

  Kind getKind() const { return Storage.getInt(); }

  ScopeName getScopeName() const {
    ASSERT(getKind() == Kind::ScopeName);
    return ScopeName(Storage.getPointer());
  }

  Identifier getAccessedValue() const {
    ASSERT(getKind() == Kind::AccessedValue);
    return Storage.getPointer();
  }

  SourceLoc getLoc() const { return Loc; }
};

/// A single scope restriction within a `@_scoped` attribute, e.g. `left: &a` in
/// `@_scoped(left: &a, right: b)`.
class ScopeRestrictionRepr {
  /// Null when not specifying a scope restriction by name, e.g. `array` in
  /// `@_scoped(array)`.
  Identifier LabelName;
  SourceLoc LabelLoc;
  ScopeRepr Scope;

public:
  ScopeRestrictionRepr(std::optional<Located<ScopeName>> label, ScopeRepr scope)
      : Scope(scope) {
    if (label) {
      LabelName = label->Item.getIdentifier();
      LabelLoc = label->Loc;
      ASSERT(!LabelName.empty());
    }
  }

  std::optional<Located<ScopeName>> getLabel() const {
    if (LabelName.empty())
      return std::nullopt;
    return Located<ScopeName>(ScopeName(LabelName), LabelLoc);
  }

  ScopeRepr getScope() const { return Scope; }
};

/// The names of scope parameters as written, with their locations.
using ScopeParamNames = ArrayRef<Located<ScopeName>>;

/// The scope parameters declared by a `@_scopeParams` attribute as written, e.g.
/// `a` and `b` in `@_scopeParams(a, b)`.
class ScopeParamListRepr final
    : private llvm::TrailingObjects<ScopeParamListRepr, Located<ScopeName>> {
  friend TrailingObjects;

  unsigned NumParams;

  explicit ScopeParamListRepr(ScopeParamNames params);

public:
  static ScopeParamListRepr *create(const ASTContext &ctx,
                                    ScopeParamNames params);

  ScopeParamNames getParams() const { return getTrailingObjects(NumParams); }
};

/// The number of function types between a position in a type and an enclosing
/// binder. Only depths measured from the same position are comparable.
class ScopeDepth {
  // Packed into ScopeRef's data.
  friend class ScopeRef;

  unsigned Value;

  explicit constexpr ScopeDepth(unsigned value) : Value(value) {}

public:
  /// The binder's own parameters and result.
  static constexpr ScopeDepth zero() { return ScopeDepth(0); }

  /// One more function type between this position and the binder.
  ScopeDepth deeper() const { return ScopeDepth(Value + 1); }

  /// One fewer function type between this position and the binder.
  ScopeDepth shallower() const {
    ASSERT(Value != 0 && "no function type to leave");
    return ScopeDepth(Value - 1);
  }

  friend bool operator==(ScopeDepth lhs, ScopeDepth rhs) {
    return lhs.Value == rhs.Value;
  }
  friend bool operator!=(ScopeDepth lhs, ScopeDepth rhs) {
    return !(lhs == rhs);
  }

  /// The element at this depth from the top of \p binders, a stack of the
  /// enclosing binders indexed by de Bruijn level, or null if the binder is
  /// further out.
  template <typename Binders>
  auto lookUpIn(Binders &&binders) const -> decltype(&binders[0]) {
    if (Value >= binders.size())
      return nullptr;
    return &binders[binders.size() - 1 - Value];
  }
};

/// A reference to a scope from within a type.
///
/// A binder's scope parameters are indexed in order: those of `self`'s type if
/// it's the outermost, then its `@_scopeParams`, then the accesses something
/// refers to.
///
/// Uses de Bruijn indexing, not levels, so that it's cheap to pass function
/// types without rewriting.
class ScopeRef {
public:
  enum class Kind : uint8_t {
    /// There was an error resolving this scope.
    Error,

    /// The global scope, which outlives every other scope. Lives "sufficiently
    /// long". Escapable types have immortal scope.
    Immortal,

    /// A scope parameter of an enclosing function or type.
    Param,

    /// The scope for the body of a call to a given function. Represents the
    /// access scope of a parameter which isn't bound or referred to. Only known
    /// to live for the body of the call.
    Body,

    /// A local access scope in the current function *other* than a parameter.
    /// Note that lifetime analysis can sometimes unify one of these local
    /// scopes with a parameter scope or even the immortal scope; other
    /// code should not assume that they cannot outlast such scopes.
    Local,

    /// A scope variable introduced within a constraint system.
    /// Should be eliminated after solving.
    UnresolvedVariable,
  };

private:
  using BitsType = uint32_t;
  static constexpr unsigned NumBits = 32;

  enum class StorageKind : BitsType {
    Singleton,
    Param,
    Local,
    UnresolvedVariable,
    Last_Kind = Param
  };

  static constexpr unsigned NumStorageKindBits = 2;
  static constexpr BitsType StorageKindMask =
    ((BitsType(1) << NumStorageKindBits) - 1) << 0;
  static_assert(llvm::isUInt<NumStorageKindBits>(BitsType(StorageKind::Last_Kind)),
                "unable to fit a ScopeRef::Kind in the given number of bits");

  static constexpr unsigned DataShift = NumStorageKindBits;
  static constexpr unsigned NumDataBits = NumBits - DataShift;
  static constexpr BitsType DataMask =
    ((BitsType(1) << NumDataBits) - 1) << DataShift;

  static constexpr unsigned IndexShift = DataShift;
  static constexpr unsigned NumIndexBits = 15;
  static constexpr BitsType IndexMask =
    ((BitsType(1) << NumIndexBits) - 1) << IndexShift;

  static constexpr unsigned DepthShift = DataShift + NumIndexBits;
  static constexpr unsigned NumDepthBits = NumDataBits - NumIndexBits;
  static constexpr BitsType DepthMask =
    ((BitsType(1) << NumDepthBits) - 1) << DepthShift;
  static_assert(DepthShift + NumDepthBits == NumBits, "used all bits");

  /// StorageKind (0...1) | Data (2...31)
  /// --------------------+---------------------
  /// Singleton           | one of the singleton Kinds (2...31)
  /// Param               | Index (2...17)          | Depth (18...31)
  ///                     |   (index 0 is Body)     |
  /// Local               | Data (2...31)
  /// Variable            | Data (2...31)
  BitsType Bits;

  StorageKind getStorageKind() const {
    return StorageKind(Bits & StorageKindMask);
  }
  BitsType getRawData() const {
    return (Bits >> DataShift);
  }
  BitsType getRawIndex() const {
    return (Bits & IndexMask) >> IndexShift;
  }
  BitsType getRawDepth() const {
    return (Bits & DepthMask) >> DepthShift;
  }
  static BitsType getRawParamData(unsigned rawIndex, unsigned rawDepth) {
    ASSERT(llvm::isUInt<NumDepthBits>(rawDepth) &&
           llvm::isUInt<NumIndexBits>(rawIndex) &&
           "scope reference overflow");
    return BitsType(rawIndex | (rawDepth << NumIndexBits));
  }

  ScopeRef(StorageKind kind, BitsType data)
      : Bits(BitsType(kind) | (data << DataShift)) {
    ASSERT(llvm::isUInt<NumDataBits>(data) && "scope reference overflow");
  }

public:
  static ScopeRef forError() {
    return {StorageKind::Singleton, BitsType(Kind::Error)};
  }

  static ScopeRef forImmortal() {
    return {StorageKind::Singleton, BitsType(Kind::Immortal)};
  }

  static ScopeRef forParam(ScopeDepth depth, unsigned index) {
    return {StorageKind::Param, getRawParamData(index + 1, depth.Value)};
  }

  static ScopeRef forBody(ScopeDepth depth) {
    return {StorageKind::Param, getRawParamData(0, depth.Value)};
  }

  /// Create a Body scope at depth 0, to use as the default access scope of a
  /// parameter.
  static ScopeRef forCallBody() { return forBody(ScopeDepth::zero()); }

  static ScopeRef forLocal(unsigned index) {
    return {StorageKind::Local, index};
  }

  static ScopeRef forUnresolvedVariable(unsigned index) {
    return {StorageKind::UnresolvedVariable, index};
  }

  Kind getKind() const {
    switch (getStorageKind()) {
    case StorageKind::Singleton:
      // We directly store the singleton Kind value as Data.
      return Kind(getRawData());

    case StorageKind::Param:
      return getRawIndex() == 0 ? Kind::Body : Kind::Param;

    case StorageKind::Local:
      return Kind::Local;

    case StorageKind::UnresolvedVariable:
      return Kind::UnresolvedVariable;
    }
    llvm_unreachable("bad kind");
  }

  /// Is this the placeholder error scope, used when there was an error
  /// resolving a scope specifier?
  bool isError() const {
    return *this == forError();
  }

  /// The number of function types between this reference and its binder.
  ///
  /// ```
  /// func with(_ a: MyArray, _ body: (@_scoped(&a) MyRef) -> Void)
  /// ```
  ///
  /// Here `&a` has depth 1, since the type of `body` is between it and the
  /// type of `with`.
  ScopeDepth getDepth() const {
    ASSERT(getStorageKind() == StorageKind::Param);
    return ScopeDepth(getRawDepth());
  }

  /// The index of the scope parameter in its binder.
  ///
  /// ```
  /// @_scopeParams(s, t)
  /// func foo(_ a: MyArray, _ b: MyArray, _ x: @_scoped(t) MyRef,
  ///          _ y: @_scoped(s) MyRef) -> @_scoped(&b) MyRef
  /// ```
  ///
  /// Here `s` and `t` have indexes 0 and 1, in the order they're declared, and
  /// `&b`, the access scope of `b`, has index 2, since the result refers to it.
  /// The accesses of `a`, `x`, and `y` are body scopes and don't have an index.
  unsigned getIndex() const {
    ASSERT(getKind() == Kind::Param);
    return getRawIndex() - 1;
  }

  unsigned getLocalIndex() const {
    ASSERT(getKind() == Kind::Local);
    return getRawData();
  }

  unsigned getUnresolvedVariableIndex() const {
    ASSERT(getKind() == Kind::UnresolvedVariable);
    return getRawData();
  }

  /// Reference the same scope from \p by more function types in.
  ///
  /// Singleton scopes are not shifted, since they are global.
  /// Local scopes might need to deal with this?
  /// Unresolved scope variables in the constraint system never should.
  ScopeRef shifted(ScopeDepth by) const {
    switch (getStorageKind()) {
    case StorageKind::Singleton:
    case StorageKind::Local:
    case StorageKind::UnresolvedVariable:
      return *this;
    case StorageKind::Param:
      return {StorageKind::Param,
              getRawParamData(getRawIndex(), getRawDepth() + by.Value)};
    }
    llvm_unreachable("unhandled kind");
  }

  /// Return the recursive properties that would apply to a type
  /// with this scope reference as a component.
  RecursiveTypeProperties getRecursiveProperties() const {
    switch (getStorageKind()) {
    case StorageKind::Singleton:
      if (isError()) return RecursiveTypeProperties::HasError;
      return {};
    case StorageKind::Local:
    case StorageKind::Param:
      return {};
    case StorageKind::UnresolvedVariable:
      return (RecursiveTypeProperties::HasTypeVariable |
              RecursiveTypeProperties::SolverAllocated);
    }
    llvm_unreachable("unhandled kind");
  }

  /// Prints `^depth.index`, `^depth.body`, or `immortal`.
  void print(llvm::raw_ostream &os) const;
  SWIFT_DEBUG_DUMP;

  BitsType getOpaqueValue() const { return Bits; }

  friend bool operator==(ScopeRef lhs, ScopeRef rhs) {
    return lhs.Bits == rhs.Bits;
  }
  friend bool operator!=(ScopeRef lhs, ScopeRef rhs) { return !(lhs == rhs); }
};

// Not all uint32_t are inhabited for `ScopeRef` (like kind = 2+), but there
// shouldn't be any uninitialized bits! This way we can just bit_cast for
// getOpaqueValue.
static_assert(std::has_unique_object_representations_v<ScopeRef>,
              "equal ScopeRefs must have equal opaque values");

/// The scope parameters a function type expects from callers, which the scopes
/// in its parameters and result can refer to.
class ScopeSignature {
  unsigned NumParams = 0;

public:
  ScopeSignature() = default;
  explicit ScopeSignature(unsigned numParams) : NumParams(numParams) {}

  unsigned getNumParams() const { return NumParams; }

  bool empty() const { return NumParams == 0; }

  void Profile(llvm::FoldingSetNodeID &ID) const { ID.AddInteger(NumParams); }

  friend bool operator==(ScopeSignature lhs, ScopeSignature rhs) {
    return lhs.NumParams == rhs.NumParams;
  }
  friend bool operator!=(ScopeSignature lhs, ScopeSignature rhs) {
    return !(lhs == rhs);
  }
};

/// Whether scope restrictions apply to the declarations in \p dc. Lifetime
/// dependencies should not be inferred, and @_lifetime should be rejected.
bool scopeRestrictionsEnabled(const DeclContext *dc);

/// Whether the type is or contains a scope-unsaturated type: a nominal type without
/// arguments for its declaration's scope parameters.
bool hasScopeUnsaturatedType(Type ty);

// FIXME: Types that differ only in scopes are reconciled after solving with a
// cast, which doesn't cover lvalues or function conversions yet.
/// \p ty without its scopes, which the constraint solver ignores: its nominal
/// types' scope arguments, and the access scopes of its function types'
/// parameters.
Type eraseScopes(Type ty);

} // end namespace swift

#endif // SWIFT_AST_SCOPERESTRICTIONS_H
