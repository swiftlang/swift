//===--- ExtInfo.h - Extended information for function types ----*- C++ -*-===//
//
// This source file is part of the Swift.org open source project
//
// Copyright (c) 2020 Apple Inc. and the Swift project authors
// Licensed under Apache License v2.0 with Runtime Library Exception
//
// See https://swift.org/LICENSE.txt for license information
// See https://swift.org/CONTRIBUTORS.txt for the list of Swift project authors
//
//===----------------------------------------------------------------------===//
//
// Defines the ASTExtInfo and SILExtInfo classes, which are used to store
// the calling convention and related information for function types in the AST
// and SIL respectively. These types are lightweight and immutable; they are
// constructed using builder-pattern style APIs to enforce invariants.
//
//===----------------------------------------------------------------------===//

#ifndef SWIFT_EXTINFO_H
#define SWIFT_EXTINFO_H

#include "swift/ABI/InvertibleProtocols.h"
#include "swift/AST/AttrKind.h"
#include "swift/AST/AutoDiff.h"
#include "swift/AST/LifetimeDependence.h"
#include "swift/AST/ScopeRestrictions.h"
#include "swift/AST/TypeAlignments.h"
#include "llvm/ADT/PointerIntPair.h"
#include "llvm/ADT/bit.h"
#include "llvm/Support/raw_ostream.h"
#include <optional>

#include <utility>

namespace clang {
class Type;
class ASTContext;
} // namespace clang

namespace swift {
class AnyFunctionType;
class ASTExtInfo;
class ASTExtInfoBuilder;
template <typename Derived>
class ASTExtInfoMethods;
class ClangModuleLoader;
class FunctionType;
class SILExtInfo;
class SILExtInfoBuilder;
class SILExtInfoStorage;
template <typename Derived>
class SILExtInfoMethods;
class SILFunctionType;
enum class SILFunctionTypeRepresentation : uint8_t;
} // namespace swift

namespace swift {

/// The formal isolation of a function type.
class FunctionTypeIsolation {
public:
  enum class Kind : uint8_t {
    /// The function is not isolated.
    NonIsolated,

    /// The function is isolated to a global actor.
    GlobalActor,

    /// The function has an isolated parameter; which one is indicated in
    /// the parameter list.
    Parameter,

    /// The function's isolation is statically erased with @isolated(any).
    Erased,

    /// Inherits isolation from the caller. This is only applicable
    /// to asynchronous function types.
    ///
    /// NOTE: The difference in between NonIsolatedNonsending and
    /// NonIsolated is that NonIsolatedNonsending is a strictly
    /// weaker form of nonisolation. While both in their bodies cannot
    /// access isolated state directly, NonIsolatedNonsending functions
    /// /are/ allowed to access state isolated to their caller via
    /// function arguments since we know that the callee will stay
    /// in the caller's isolation domain. In contrast, NonIsolated
    /// is strongly nonisolated and is not allowed to access /any/
    /// isolated state (even via function parameters) since it is
    /// considered safe to run on /any/ actor.
    NonIsolatedNonsending,
  };

  static constexpr size_t NumBits = 3; // future-proof this slightly
  static constexpr size_t Mask = (1 << NumBits) - 1;

private:
  llvm::PointerIntPair<Type, NumBits, Kind> value;

  FunctionTypeIsolation(Kind kind, Type type = Type()) : value(type, kind) {}

public:
  static FunctionTypeIsolation forNonIsolated() {
    return { Kind::NonIsolated };
  }
  static FunctionTypeIsolation forGlobalActor(Type type) {
    assert(type && "creating global actor isolation without an actor type");
    return { Kind::GlobalActor, type };
  }
  static FunctionTypeIsolation forParameter() {
    return { Kind::Parameter };
  }
  static FunctionTypeIsolation forErased() {
    return { Kind::Erased };
  }
  static FunctionTypeIsolation forNonisolatedNonsending() {
    return { Kind::NonIsolatedNonsending };
  }

  
  Kind getKind() const { return value.getInt(); }
  bool isNonIsolated() const {
    return getKind() == Kind::NonIsolated;
  }
  bool isGlobalActor() const {
    return getKind() == Kind::GlobalActor;
  }
  Type getGlobalActorType() const {
    assert(getKind() == Kind::GlobalActor);
    return value.getPointer();
  }
  bool isParameter() const {
    return getKind() == Kind::Parameter;
  }
  bool isErased() const {
    return getKind() == Kind::Erased;
  }
  bool isNonisolatedNonsending() const {
    return getKind() == Kind::NonIsolatedNonsending;
  }

  /// Two function type isolations are equal if they have the same kind and
  /// (when applicable) the same global actor types.
  ///
  /// Exact equality is the right thing to ask about when deciding whether
  /// two isolations are the same statically, because we have to treat
  /// different specializations of the same generic global actor type
  /// as potentially different isolations. (Of course, you must be comparing
  /// types that have been mapped into the same context.)
  ///
  /// Exact equality is *not* the right thing to ask about when deciding
  /// whether two isolations might be the same dynamically, because two
  /// different specializations of the same generic global actor type
  /// could absolutely end up being the same in concrete specialization.
  bool operator==(FunctionTypeIsolation other) const {
    return value == other.value;
  }
  bool operator!=(FunctionTypeIsolation other) const {
    return value != other.value;
  }

  // The opaque accessors below are just for the benefit of ExtInfoBuilder,
  // which finds it convenient to break down the type separately.  Normal
  // clients should use the accessors above.

  Type getOpaqueType() const {
    return value.getPointer();
  }

  static FunctionTypeIsolation fromOpaqueValues(Kind kind, Type type) {
    return FunctionTypeIsolation(kind, type);
  }
};

/// For now, the kinds of isolation we carry on SIL function types
/// are significantly reduced compared to AST function types.
/// Isolation is not part of the SIL function model after the
/// early portion of the pipeline.
class SILFunctionTypeIsolation {
public:
  enum Kind : uint8_t {
    /// We don't normally record isolation in SIL function types,
    /// so the empty case here is "unknown".
    Unknown,

    /// Inherits isolation from the caller. This is only applicable
    /// to asynchronous function types. This corresponds to
    /// `nonisolated(nonsending)` modifier.
    NonisolatedNonsending,

    /// The isolation of the function has been statically erased.
    /// This corresponds to @isolated(any).
    Erased,
  };

  static constexpr size_t NumBits = 3; // future-proof this slightly
  static constexpr uintptr_t Mask = (uintptr_t(1) << NumBits) - 1;

private:
  // We do not use a pointer int pair, since it is not a literal type.
  llvm::PointerIntPair<CanType, NumBits, Kind> value;

  SILFunctionTypeIsolation(Kind kind, CanType type = CanType())
      : value(type, kind) {}

public:
  static SILFunctionTypeIsolation forUnknown() { return {Kind::Unknown}; }

  static SILFunctionTypeIsolation forNonisolatedNonsending() {
    return {Kind::NonisolatedNonsending};
  }

  static SILFunctionTypeIsolation forErased() { return {Kind::Erased}; }

  bool operator==(const SILFunctionTypeIsolation &other) const {
    if (getKind() != other.getKind())
      return false;

    switch (getKind()) {
    case Kind::Unknown:
    case Kind::NonisolatedNonsending:
    case Kind::Erased:
      return true;
    }
    llvm_unreachable("covered switch");
  }

  Kind getKind() const { return value.getInt(); }

  bool isUnknown() const { return getKind() == Kind::Unknown; }
  bool isNonisolatedNonsending() const {
    return getKind() == Kind::NonisolatedNonsending;
  }
  bool isErased() const { return getKind() == Kind::Erased; }

  // The opaque accessors below are just for the benefit of SILExtInfoBuilder,
  // which finds it convenient to break down the type separately.  Normal
  // clients should use the accessors above.

  CanType getOpaqueType() const { return value.getPointer(); }

  static SILFunctionTypeIsolation fromOpaqueValues(Kind kind, CanType type) {
    return SILFunctionTypeIsolation(kind, type);
  }

  static SILFunctionTypeIsolation fromAST(FunctionTypeIsolation isolation) {
    switch (isolation.getKind()) {
    case FunctionTypeIsolation::Kind::NonIsolatedNonsending:
      return forNonisolatedNonsending();
    case FunctionTypeIsolation::Kind::Erased:
      return forErased();
    case FunctionTypeIsolation::Kind::NonIsolated:
    case FunctionTypeIsolation::Kind::GlobalActor:
    case FunctionTypeIsolation::Kind::Parameter:
      return forUnknown();
    }
    llvm_unreachable("covered switch");
  }
};

// MARK: - ClangTypeInfo
/// Wrapper class for storing a clang::Type in an (AST|SIL)ExtInfo.
class ClangTypeInfo {
  friend AnyFunctionType;
  friend FunctionType;
  friend SILFunctionType;
  friend ASTExtInfoBuilder;
  template <typename Derived>
  friend class ASTExtInfoMethods;
  friend SILExtInfoBuilder;
  friend SILExtInfoStorage;
  template <typename Derived>
  friend class SILExtInfoMethods;

  // [NOTE: ClangTypeInfo-contents]
  // We preserve a full clang::Type *, not a clang::FunctionType * as:
  // 1. We need to keep sugar in case we need to present an error to the user
  //    (for AnyFunctionType).
  // 2. The actual type being stored is [ignoring sugar] either a
  //    clang::PointerType, a clang::BlockPointerType, or a
  //    clang::ReferenceType which points to a clang::FunctionType.
  //
  // When used as a part of SILFunctionType, the type is canonical.
  const clang::Type *type;

  constexpr ClangTypeInfo() : type(nullptr) {}
  constexpr ClangTypeInfo(const clang::Type *type) : type(type) {}

  friend bool operator==(ClangTypeInfo lhs, ClangTypeInfo rhs);
  friend bool operator!=(ClangTypeInfo lhs, ClangTypeInfo rhs);
  ClangTypeInfo getCanonical() const;

public:
  constexpr const clang::Type *getType() const { return type; }

  constexpr bool empty() const { return !type; }

  /// Use the ClangModuleLoader to print the Clang type as a string.
  void printType(ClangModuleLoader *cml, llvm::raw_ostream &os) const;

  void dump(llvm::raw_ostream &os, const clang::ASTContext &ctx) const;
};

// MARK: - UnexpectedClangTypeError
/// Potential errors when trying to store a Clang type in an ExtInfo.
struct UnexpectedClangTypeError {
  enum class Kind {
    NullForCOrBlock,
    NonnullForNonCOrBlock,
    NotBlockPointer,
    NotFunctionPointerOrReference,
    NonCanonical,
  };
  const Kind errorKind;
  const clang::Type *type;

  static std::optional<UnexpectedClangTypeError>
  checkClangType(SILFunctionTypeRepresentation fnRep, const clang::Type *type,
                 bool expectNonnullForCOrBlock, bool expectCanonical);

  void dump();
};

// MARK: - FunctionTypeRepresentation
/// The representation form of a function.
enum class FunctionTypeRepresentation : uint8_t {
  /// A "thick" function that carries a context pointer to reference captured
  /// state. The default native function representation.
  Swift = 0,

  /// A thick function that is represented as an Objective-C block.
  Block,

  /// A "thin" function that needs no context.
  Thin,

  /// A C function pointer (or reference), which is thin and also uses the C
  /// calling convention.
  CFunctionPointer,

  /// The value of the greatest AST function representation.
  Last = CFunctionPointer,
};

// MARK: - SILFunctionTypeRepresentation

/// The representation form of a SIL function.
///
/// This is a superset of FunctionTypeRepresentation. The common representations
/// must share an enum value.
///
/// TODO: The overlap of SILFunctionTypeRepresentation and
/// FunctionTypeRepresentation is a total hack necessitated by the way SIL
/// TypeLowering is currently written. We ought to refactor TypeLowering so that
/// it is not necessary to distinguish these cases.
enum class SILFunctionTypeRepresentation : uint8_t {
  /// A freestanding thick function.
  Thick = uint8_t(FunctionTypeRepresentation::Swift),

  /// A thick function that is represented as an Objective-C block.
  Block = uint8_t(FunctionTypeRepresentation::Block),

  /// A freestanding thin function that needs no context.
  Thin = uint8_t(FunctionTypeRepresentation::Thin),

  /// A C function pointer, which is thin and also uses the C calling
  /// convention.
  CFunctionPointer = uint8_t(FunctionTypeRepresentation::CFunctionPointer),

  /// The value of the greatest AST function representation.
  LastAST = uint8_t(FunctionTypeRepresentation::Last),

  /// The value of the least SIL-only function representation.
  FirstSIL = 8,

  /// A Swift instance method.
  Method = FirstSIL,

  /// An Objective-C method.
  ObjCMethod,

  /// A Swift protocol witness.
  WitnessMethod,

  /// A closure invocation function that has not been bound to a context.
  Closure,

  /// A C++ method that takes a "this" argument (not a static C++ method or
  /// constructor). Except for
  /// handling the "this" argument, has the same behavior as "CFunctionPointer".
  CXXMethod,

  /// A KeyPath accessor function, which is thin and also uses the variadic
  /// length generic components serialization in trailing buffer.
  /// Each representation has a different convention for which parameters
  /// have serialized generic type info.
  KeyPathAccessorGetter,
  KeyPathAccessorSetter,
  KeyPathAccessorEquals,
  KeyPathAccessorHash,

  /// A COM interface method. The interface pointer is passed as the first
  /// argument using the foreign calling convention.
  COMMethod,
};

/// Returns true if the function with this convention doesn't carry a context.
constexpr bool
isThinRepresentation(FunctionTypeRepresentation rep) {
  switch (rep) {
    case FunctionTypeRepresentation::Swift:
    case FunctionTypeRepresentation::Block:
      return false;
    case FunctionTypeRepresentation::Thin:
    case FunctionTypeRepresentation::CFunctionPointer:
      return true;
  }
  llvm_unreachable("Unhandled FunctionTypeRepresentation in switch.");
}

/// Returns true if the function with this convention doesn't carry a context.
constexpr bool
isThinRepresentation(SILFunctionTypeRepresentation rep) {
  switch (rep) {
  case SILFunctionTypeRepresentation::Thick:
  case SILFunctionTypeRepresentation::Block:
    return false;
  case SILFunctionTypeRepresentation::Thin:
  case SILFunctionTypeRepresentation::Method:
  case SILFunctionTypeRepresentation::ObjCMethod:
  case SILFunctionTypeRepresentation::WitnessMethod:
  case SILFunctionTypeRepresentation::CFunctionPointer:
  case SILFunctionTypeRepresentation::Closure:
  case SILFunctionTypeRepresentation::COMMethod:
  case SILFunctionTypeRepresentation::CXXMethod:
  case SILFunctionTypeRepresentation::KeyPathAccessorGetter:
  case SILFunctionTypeRepresentation::KeyPathAccessorSetter:
  case SILFunctionTypeRepresentation::KeyPathAccessorEquals:
  case SILFunctionTypeRepresentation::KeyPathAccessorHash:
    return true;
  }
  llvm_unreachable("Unhandled SILFunctionTypeRepresentation in switch.");
}

/// Returns true if the function with this convention carries a context.
template <typename Repr>
constexpr bool
isThickRepresentation(Repr repr) {
  return !isThinRepresentation(repr);
}

/// Returns true if the function with this convention receives generic arguments
/// from KeyPath argument buffer.
constexpr bool
isKeyPathAccessorRepresentation(SILFunctionTypeRepresentation rep) {
  switch (rep) {
    case SILFunctionTypeRepresentation::KeyPathAccessorGetter:
    case SILFunctionTypeRepresentation::KeyPathAccessorSetter:
    case SILFunctionTypeRepresentation::KeyPathAccessorEquals:
    case SILFunctionTypeRepresentation::KeyPathAccessorHash:
      return true;
    case SILFunctionTypeRepresentation::Thick:
    case SILFunctionTypeRepresentation::Block:
    case SILFunctionTypeRepresentation::Thin:
    case SILFunctionTypeRepresentation::Method:
    case SILFunctionTypeRepresentation::ObjCMethod:
    case SILFunctionTypeRepresentation::WitnessMethod:
    case SILFunctionTypeRepresentation::CFunctionPointer:
    case SILFunctionTypeRepresentation::Closure:
    case SILFunctionTypeRepresentation::CXXMethod:
    case SILFunctionTypeRepresentation::COMMethod:
      return false;
  }
  llvm_unreachable("Unhandled SILFunctionTypeRepresentation in switch.");
}


constexpr SILFunctionTypeRepresentation
convertRepresentation(FunctionTypeRepresentation rep) {
  switch (rep) {
  case FunctionTypeRepresentation::Swift:
    return SILFunctionTypeRepresentation::Thick;
  case FunctionTypeRepresentation::Block:
    return SILFunctionTypeRepresentation::Block;
  case FunctionTypeRepresentation::Thin:
    return SILFunctionTypeRepresentation::Thin;
  case FunctionTypeRepresentation::CFunctionPointer:
    return SILFunctionTypeRepresentation::CFunctionPointer;
  }
  llvm_unreachable("Unhandled FunctionTypeRepresentation!");
}

inline std::optional<FunctionTypeRepresentation>
convertRepresentation(SILFunctionTypeRepresentation rep) {
  switch (rep) {
  case SILFunctionTypeRepresentation::Thick:
    return {FunctionTypeRepresentation::Swift};
  case SILFunctionTypeRepresentation::Block:
    return {FunctionTypeRepresentation::Block};
  case SILFunctionTypeRepresentation::Thin:
    return {FunctionTypeRepresentation::Thin};
  case SILFunctionTypeRepresentation::COMMethod:
  case SILFunctionTypeRepresentation::CXXMethod:
  case SILFunctionTypeRepresentation::CFunctionPointer:
    return {FunctionTypeRepresentation::CFunctionPointer};
  case SILFunctionTypeRepresentation::Method:
  case SILFunctionTypeRepresentation::ObjCMethod:
  case SILFunctionTypeRepresentation::WitnessMethod:
  case SILFunctionTypeRepresentation::Closure:
  case SILFunctionTypeRepresentation::KeyPathAccessorGetter:
  case SILFunctionTypeRepresentation::KeyPathAccessorSetter:
  case SILFunctionTypeRepresentation::KeyPathAccessorEquals:
  case SILFunctionTypeRepresentation::KeyPathAccessorHash:
    return std::nullopt;
  }
  llvm_unreachable("Unhandled SILFunctionTypeRepresentation!");
}

/// Can this calling convention result in a function being called indirectly
/// through the runtime.
constexpr bool canBeCalledIndirectly(SILFunctionTypeRepresentation rep) {
  switch (rep) {
  case SILFunctionTypeRepresentation::Thick:
  case SILFunctionTypeRepresentation::Thin:
  case SILFunctionTypeRepresentation::CFunctionPointer:
  case SILFunctionTypeRepresentation::Block:
  case SILFunctionTypeRepresentation::Closure:
  case SILFunctionTypeRepresentation::COMMethod:
  case SILFunctionTypeRepresentation::CXXMethod:
    return false;
  case SILFunctionTypeRepresentation::ObjCMethod:
  case SILFunctionTypeRepresentation::Method:
  case SILFunctionTypeRepresentation::WitnessMethod:
  case SILFunctionTypeRepresentation::KeyPathAccessorGetter:
  case SILFunctionTypeRepresentation::KeyPathAccessorSetter:
  case SILFunctionTypeRepresentation::KeyPathAccessorEquals:
  case SILFunctionTypeRepresentation::KeyPathAccessorHash:
    return true;
  }

  llvm_unreachable("Unhandled SILFunctionTypeRepresentation in switch.");
}

template <typename Repr> constexpr bool shouldStoreClangType(Repr repr) {
  static_assert(std::is_same<Repr, FunctionTypeRepresentation>::value ||
                    std::is_same<Repr, SILFunctionTypeRepresentation>::value,
                "Expected a Representation type as the argument type.");
  switch (static_cast<SILFunctionTypeRepresentation>(repr)) {
  case SILFunctionTypeRepresentation::CFunctionPointer:
  case SILFunctionTypeRepresentation::Block:
  case SILFunctionTypeRepresentation::CXXMethod:
    return true;
  case SILFunctionTypeRepresentation::COMMethod:
  case SILFunctionTypeRepresentation::ObjCMethod:
  case SILFunctionTypeRepresentation::Thick:
  case SILFunctionTypeRepresentation::Thin:
  case SILFunctionTypeRepresentation::Method:
  case SILFunctionTypeRepresentation::WitnessMethod:
  case SILFunctionTypeRepresentation::Closure:
  case SILFunctionTypeRepresentation::KeyPathAccessorGetter:
  case SILFunctionTypeRepresentation::KeyPathAccessorSetter:
  case SILFunctionTypeRepresentation::KeyPathAccessorEquals:
  case SILFunctionTypeRepresentation::KeyPathAccessorHash:
    return false;
  }
  llvm_unreachable("Unhandled SILFunctionTypeRepresentation.");
}

// MARK: - ExecutionSemantics

/// Encodes the execution semantics of a function type into the raw value of
/// the two-bit field that stores them in an ExtInfo. Zero means that the
/// function type has no restriction on how many times it can be called.
constexpr unsigned
encodeExecutionSemantics(std::optional<ExecutionSemantics> semantics) {
  return semantics ? unsigned(*semantics) + 1 : 0;
}

/// Decodes the raw value of an ExtInfo field produced by
/// \c encodeExecutionSemantics().
constexpr std::optional<ExecutionSemantics>
decodeExecutionSemantics(unsigned rawValue) {
  if (rawValue == 0)
    return std::nullopt;
  return ExecutionSemantics(rawValue - 1);
}

static_assert(unsigned(ExecutionSemantics::Last_ExecutionSemantics) + 1 <= 0x3,
              "execution semantics don't fit in two bits");

/// Returns the invertible protocols that a function type with the execution
/// semantics \p semantics suppresses. An at-most-once function value
/// can't be copied, and an exactly-once value can't be destroyed implicitly
/// either.
constexpr InvertibleProtocolSet
getSuppressedInvertibleProtocols(std::optional<ExecutionSemantics> semantics) {
  InvertibleProtocolSet inverses;
  if (semantics) {
    inverses.insert(InvertibleProtocolKind::Copyable);
    if (*semantics == ExecutionSemantics::Once)
      inverses.insert(InvertibleProtocolKind::Deinitable);
  }
  return inverses;
}

/// Returns the execution semantics of a function type that suppresses the
/// invertible protocols \p inverses. See
/// \c getSuppressedInvertibleProtocols().
constexpr std::optional<ExecutionSemantics>
getExecutionSemanticsSuppressing(InvertibleProtocolSet inverses) {
  if (!inverses.contains(InvertibleProtocolKind::Copyable))
    return std::nullopt;
  if (inverses.contains(InvertibleProtocolKind::Deinitable))
    return ExecutionSemantics::Once;
  return ExecutionSemantics::AtMostOnce;
}

/// Returns true if a function value with the execution semantics \p from can
/// be converted to a function type with the execution semantics \p to.
///
/// A conversion can suppress more invertible protocols, but never fewer. So a
/// plain function can become at-most-once, and either one can become
/// exactly-once.
constexpr bool
canConvertExecutionSemantics(std::optional<ExecutionSemantics> from,
                             std::optional<ExecutionSemantics> to) {
  return (getSuppressedInvertibleProtocols(from) -
          getSuppressedInvertibleProtocols(to))
      .empty();
}

/// A property of a function type that the constraint system can make depend on
/// a type that isn't resolved yet, such as the base type of a partially applied
/// member reference.
enum class TypeDependenceKind : uint8_t {
  /// Whether the function is @Sendable.
  Sendable,
  /// The execution semantics of the function, e.g. exactly or at-most once.
  ExecutionSemantics,

  Last = ExecutionSemantics
};

enum : unsigned {
  NumTypeDependenceKinds = unsigned(TypeDependenceKind::Last) + 1
};

// MARK: - ASTExtInfoStorage
/// The fields and getters for \c ASTExtInfo or \c ASTExtInfoBuilder.
class ASTExtInfoStorage {
  friend AnyFunctionType;
  friend ASTExtInfoBuilder;
  friend ASTExtInfo;
  template <typename Derived>
  friend class ASTExtInfoMethods;

  // If bits are added or removed, then TypeBase::NumAFTExtInfoBits
  // and NumMaskBits must be updated, and they must match.
  //
  // clang-format off
  //   |representation|noEscape|concurrent|async|throws|isolation|differentiability| SendingResult |inout_result|execution_semantics| coroutine | preconcurrency |
  //   |    0 .. 3    |    4   |    5     |  6  |   7  | 8 .. 10 |     11 .. 13    |         14    |     15     |      16 .. 17     |    18     |       19       |
  // clang-format on
  //
  enum : unsigned {
    RepresentationMask = 0xF << 0,
    NoEscapeMask = 1 << 4,
    SendableMask = 1 << 5,
    AsyncMask = 1 << 6,
    ThrowsMask = 1 << 7,
    IsolationMaskOffset = 8,
    IsolationMask = 0x7 << IsolationMaskOffset,
    DifferentiabilityMaskOffset = 11,
    DifferentiabilityMask = 0x7 << DifferentiabilityMaskOffset,
    SendingResultMask = 1 << 14,
    InOutResultMask = 1 << 15,
    ExecutionSemanticsMaskOffset = 16,
    ExecutionSemanticsMask = 0x3 << ExecutionSemanticsMaskOffset,
    CoroutineMask = 1 << 18,
    PreconcurrencyMask = 1 << 19,
    NumMaskBits = 20
  };

  static_assert(FunctionTypeIsolation::Mask == 0x7, "update mask manually");

  unsigned bits; // Naturally sized for speed.

  ScopeSignature scopeSignature;

  ClangTypeInfo clangTypeInfo;

  Type globalActor;
  Type thrownError;

public:
  /// A type that a property of the function depends on, along with the kind of
  /// that property.
  using TypeDependency =
      llvm::PointerIntPair<TypeBase *, 2, TypeDependenceKind>;
  static_assert(NumTypeDependenceKinds <= 4,
                "the kind has to fit in the low bits of a type pointer");

private:
  /// The types that properties of the function depend on, at most one per
  /// \c TypeDependenceKind. They're ordered by kind so that equal
  /// ExtInfos profile the same. Only used within the constraint system: a
  /// dependent type must contain type variables, and the property it
  /// determines is left at its default until the dependence is resolved. Like
  /// the dependent types themselves, the array is allocated in the constraint
  /// solver's arena.
  ArrayRef<TypeDependency> typeDependencies;

  ArrayRef<LifetimeDependenceInfo> lifetimeDependencies;

  using Representation = FunctionTypeRepresentation;

  ASTExtInfoStorage(unsigned bits, ClangTypeInfo clangTypeInfo,
                    Type globalActor, Type thrownError,
                    ArrayRef<TypeDependency> typeDependencies,
                    ArrayRef<LifetimeDependenceInfo> lifetimeDependencies,
                    ScopeSignature scopeSignature)
      : bits(bits), scopeSignature(scopeSignature),
        clangTypeInfo(clangTypeInfo), globalActor(globalActor),
        thrownError(thrownError), typeDependencies(typeDependencies),
        lifetimeDependencies(lifetimeDependencies) {}

  // Private so that an ASTExtInfo can't be assigned a builder's unchecked
  // storage.
  ASTExtInfoStorage(const ASTExtInfoStorage &) = default;
  ASTExtInfoStorage &operator=(const ASTExtInfoStorage &) = default;

  constexpr unsigned getBits() const { return bits; }

  template <unsigned Mask>
  void setBits(unsigned value) {
    bits = (bits & ~Mask) | (value << llvm::countr_zero_constexpr(Mask));
  }

protected:
  void checkInvariants() const;

public:
  constexpr Representation getRepresentation() const {
    unsigned rawRep = bits & RepresentationMask;
    return Representation(rawRep);
  }

  constexpr bool isNoEscape() const { return bits & NoEscapeMask; }

  constexpr bool isSendable() const { return bits & SendableMask; }

  constexpr bool isAsync() const { return bits & AsyncMask; }

  constexpr bool isThrowing() const { return bits & ThrowsMask; }

  constexpr bool hasSendingResult() const { return bits & SendingResultMask; }

  constexpr std::optional<ExecutionSemantics> getExecutionSemantics() const {
    return decodeExecutionSemantics((bits & ExecutionSemanticsMask) >>
                                    ExecutionSemanticsMaskOffset);
  }

  /// Returns true if values of this function type can be called at most once.
  /// This is true for function types that may either be called exactly once or
  /// at most once.
  constexpr bool hasCalledAtMostOnceSemantics() const {
    return getExecutionSemantics().has_value();
  }

  /// Returns true if values of this function type must be called exactly
  /// once, which is true only for exactly-once function types.
  constexpr bool isCalledOnce() const {
    return getExecutionSemantics() == ExecutionSemantics::Once;
  }

  /// Returns true if values of this function type can't be copied.
  constexpr bool isNoncopyable() const {
    return getSuppressedInvertibleProtocols(getExecutionSemantics())
        .contains(InvertibleProtocolKind::Copyable);
  }

  /// Returns true if values of this function type can't be destroyed
  /// implicitly.
  constexpr bool isNondeinitable() const {
    return getSuppressedInvertibleProtocols(getExecutionSemantics())
        .contains(InvertibleProtocolKind::Deinitable);
  }

  /// Returns true if calling a value of this function type consumes the value.
  constexpr bool isCallConsuming() const {
    return hasCalledAtMostOnceSemantics();
  }

  constexpr bool isCoroutine() const { return bits & CoroutineMask; }

  /// Whether this function type carries a `@preconcurrency` compatibility
  /// treatment. Unlike `@Sendable` or isolation, this bit never affects
  /// calling convention, ABI, or mangling: it records that the declaration
  /// this type was computed from predates concurrency, so that
  /// ActorIsolationChecker and SILGen can interpret the retained
  /// concurrency attributes leniently instead of requiring a stripped
  /// adjusted type plus conversion nodes.
  constexpr bool isPreconcurrency() const {
    return bits & PreconcurrencyMask;
  }

  constexpr DifferentiabilityKind getDifferentiabilityKind() const {
    return DifferentiabilityKind((bits & DifferentiabilityMask) >>
                                 DifferentiabilityMaskOffset);
  }

  constexpr bool isDifferentiable() const {
    return getDifferentiabilityKind() >
           DifferentiabilityKind::NonDifferentiable;
  }

  ClangTypeInfo getClangTypeInfo() const { return clangTypeInfo; }

  constexpr SILFunctionTypeRepresentation getSILRepresentation() const {
    unsigned rawRep = bits & RepresentationMask;
    return SILFunctionTypeRepresentation(rawRep);
  }

  Type getGlobalActor() const { return globalActor; }
  Type getThrownError() const { return thrownError; }

  /// The type that \p kind of the function depends on, if any. This is only
  /// used within the constraint system, and will contain type variables if
  /// present.
  Type getTypeDependencyFor(TypeDependenceKind kind) const {
    return findTypeDependency(typeDependencies, kind);
  }

  /// Finds the type that \p kind depends on among \p typeDependencies, if any.
  static Type findTypeDependency(ArrayRef<TypeDependency> typeDependencies,
                                 TypeDependenceKind kind) {
    for (auto dependentType : typeDependencies) {
      if (dependentType.getInt() == kind)
        return dependentType.getPointer();
    }
    return Type();
  }

  ArrayRef<TypeDependency> getTypeDependencies() const {
    return typeDependencies;
  }

  ScopeSignature getScopeSignature() const { return scopeSignature; }

  ArrayRef<LifetimeDependenceInfo> getLifetimeDependencies() const {
    return lifetimeDependencies;
  }

  FunctionTypeIsolation::Kind getIsolationKind() const {
    return getIsolationKindFromBits(bits);
  }
  static FunctionTypeIsolation::Kind getIsolationKindFromBits(unsigned bits) {
    return FunctionTypeIsolation::Kind(
             (bits & IsolationMask) >> IsolationMaskOffset);
  }
  bool isIsolationStaticallyErased() const {
    return getIsolationKind() == FunctionTypeIsolation::Kind::Erased;
  }
  static bool hasGlobalActorFromBits(unsigned bits) {
    return getIsolationKindFromBits(bits)
             == FunctionTypeIsolation::Kind::GlobalActor;
  }

  FunctionTypeIsolation getIsolation() const {
    return FunctionTypeIsolation::fromOpaqueValues(getIsolationKind(),
                                                   globalActor);
  }

  constexpr bool hasInOutResult() const { return bits & InOutResultMask; }

  constexpr bool hasSelfParam() const {
    switch (getSILRepresentation()) {
    case SILFunctionTypeRepresentation::Thick:
    case SILFunctionTypeRepresentation::Block:
    case SILFunctionTypeRepresentation::Thin:
    case SILFunctionTypeRepresentation::CFunctionPointer:
    case SILFunctionTypeRepresentation::Closure:
    case SILFunctionTypeRepresentation::KeyPathAccessorGetter:
    case SILFunctionTypeRepresentation::KeyPathAccessorSetter:
    case SILFunctionTypeRepresentation::KeyPathAccessorEquals:
    case SILFunctionTypeRepresentation::KeyPathAccessorHash:
      return false;
    case SILFunctionTypeRepresentation::ObjCMethod:
    case SILFunctionTypeRepresentation::Method:
    case SILFunctionTypeRepresentation::WitnessMethod:
    case SILFunctionTypeRepresentation::COMMethod:
    case SILFunctionTypeRepresentation::CXXMethod:
      return true;
    }
    llvm_unreachable("Unhandled SILFunctionTypeRepresentation in switch.");
  }

  /// True if the function representation carries context.
  constexpr bool hasContext() const {
    return isThickRepresentation(getSILRepresentation());
  }

  void Profile(llvm::FoldingSetNodeID &ID) const {
    ID.AddInteger(bits);
    ID.AddPointer(clangTypeInfo.getType());
    ID.AddPointer(globalActor.getPointer());
    ID.AddPointer(thrownError.getPointer());
    for (auto dependentType : typeDependencies) {
      ID.AddInteger(unsigned(dependentType.getInt()));
      ID.AddPointer(dependentType.getPointer());
    }
    for (auto info : lifetimeDependencies) {
      info.Profile(ID);
    }
    scopeSignature.Profile(ID);
  }
}; // end ASTExtInfoStorage

// MARK: - ASTExtInfoMethods
/// The \c withX methods of \c ASTExtInfoBuilder and \c ASTExtInfo. Each
/// returns a copy of \p Derived with one property changed.
template <typename Derived>
class ASTExtInfoMethods : public ASTExtInfoStorage {
protected:
  explicit ASTExtInfoMethods(ASTExtInfoStorage storage)
      : ASTExtInfoStorage(storage) {}

private:
  template <unsigned Mask>
  Derived withBits(unsigned value) const {
    ASTExtInfoStorage result = *this;
    result.setBits<Mask>(value);
    return Derived(result);
  }

  template <auto Field, typename T>
  Derived withField(T value) const {
    ASTExtInfoStorage result = *this;
    result.*Field = value;
    return Derived(result);
  }

public:
  // Note that we don't have setters. That is by design, use
  // the following with methods instead of mutating these objects.
  [[nodiscard]]
  Derived withRepresentation(Representation rep) const {
    ASTExtInfoStorage result = *this;
    result.setBits<RepresentationMask>(unsigned(rep));
    if (!shouldStoreClangType(rep))
      result.clangTypeInfo = ClangTypeInfo();
    return Derived(result);
  }
  [[nodiscard]]
  Derived withNoEscape(bool noEscape = true) const {
    return withBits<NoEscapeMask>(noEscape);
  }
  [[nodiscard]]
  Derived withSendable(bool concurrent = true) const {
    return withBits<SendableMask>(concurrent);
  }
  [[nodiscard]]
  Derived withAsync(bool async = true) const {
    return withBits<AsyncMask>(async);
  }
  [[nodiscard]]
  Derived withThrows(bool throws, Type thrownError) const {
    assert(throws || !thrownError);
    ASTExtInfoStorage result = *this;
    result.setBits<ThrowsMask>(throws);
    result.thrownError = thrownError;
    return Derived(result);
  }

  /// Sets the type that \p kind depends on, or removes the dependence if
  /// \p type is null.
  [[nodiscard]] Derived withTypeDependency(TypeDependenceKind kind,
                                           Type type) const;

  [[nodiscard]]
  Derived withThrows() const {
    return withThrows(true, Type());
  }

  [[nodiscard]] Derived withSendingResult(bool sending = true) const {
    return withBits<SendingResultMask>(sending);
  }

  [[nodiscard]]
  Derived withCoroutine(bool coroutine = true) const {
    return withBits<CoroutineMask>(coroutine);
  }

  [[nodiscard]]
  Derived withPreconcurrency(bool preconcurrency = true) const {
    return withBits<PreconcurrencyMask>(preconcurrency);
  }

  [[nodiscard]]
  Derived
  withDifferentiabilityKind(DifferentiabilityKind differentiability) const {
    return withBits<DifferentiabilityMask>(unsigned(differentiability));
  }
  [[nodiscard]]
  Derived withClangFunctionType(const clang::Type *type) const {
    return withField<&ASTExtInfoStorage::clangTypeInfo>(ClangTypeInfo(type));
  }

  /// Put a SIL representation in the ExtInfo.
  ///
  /// SIL type lowering transiently generates AST function types with SIL
  /// representations. However, they shouldn't persist in the AST, and
  /// don't need to be parsed, printed, or serialized.
  [[nodiscard]]
  Derived withSILRepresentation(SILFunctionTypeRepresentation rep) const {
    ASTExtInfoStorage result = *this;
    result.setBits<RepresentationMask>(unsigned(rep));
    if (!shouldStoreClangType(rep))
      result.clangTypeInfo = ClangTypeInfo();
    return Derived(result);
  }

  /// \p lifetimeDependencies should be arena allocated and not a temporary
  /// Function types are allocated on the are arena and their ExtInfo should be
  /// valid throughout their lifetime.
  [[nodiscard]] Derived withLifetimeDependencies(
      llvm::ArrayRef<LifetimeDependenceInfo> lifetimeDependencies) const {
    return withField<&ASTExtInfoStorage::lifetimeDependencies>(
        lifetimeDependencies);
  }

  [[nodiscard]] Derived withLifetimeDependencies(
      SmallVectorImpl<LifetimeDependenceInfo> lifetimeDependencies) const =
      delete;

  [[nodiscard]]
  Derived withIsolation(FunctionTypeIsolation isolation) const {
    ASTExtInfoStorage result = *this;
    result.setBits<IsolationMask>(unsigned(isolation.getKind()));
    result.globalActor = isolation.getOpaqueType();
    return Derived(result);
  }

  [[nodiscard]]
  Derived withoutIsolation() const {
    return withIsolation(FunctionTypeIsolation::forNonIsolated());
  }

  [[nodiscard]]
  Derived withGlobalActor(Type globalActor) const {
    return withIsolation(FunctionTypeIsolation::forGlobalActor(globalActor));
  }

  [[nodiscard]] Derived withHasInOutResult() const {
    return withBits<InOutResultMask>(true);
  }

  [[nodiscard]] Derived withExecutionSemantics(
      std::optional<ExecutionSemantics> executionSemantics) const {
    return withBits<ExecutionSemanticsMask>(
        encodeExecutionSemantics(executionSemantics));
  }

  [[nodiscard]] Derived
  withScopeSignature(ScopeSignature scopeSignature) const {
    return withField<&ASTExtInfoStorage::scopeSignature>(scopeSignature);
  }

  bool isEqualTo(Derived other, bool useClangTypes) const {
    return bits == other.bits &&
           (useClangTypes ? (clangTypeInfo == other.clangTypeInfo) : true) &&
           globalActor.getPointer() == other.globalActor.getPointer() &&
           thrownError.getPointer() == other.thrownError.getPointer() &&
           lifetimeDependencies == other.lifetimeDependencies &&
           scopeSignature == other.scopeSignature;
  }
}; // end ASTExtInfoMethods

// MARK: - ASTExtInfoBuilder
/// A builder type for creating an \c ASTExtInfo.
///
/// The main API public includes the \c withXYZ and \p build() methods.
class ASTExtInfoBuilder : public ASTExtInfoMethods<ASTExtInfoBuilder> {
  friend ASTExtInfoMethods<ASTExtInfoBuilder>;
  friend ASTExtInfo;

  explicit ASTExtInfoBuilder(ASTExtInfoStorage storage)
      : ASTExtInfoMethods(storage) {}

public:
  /// An ExtInfoBuilder for a typical Swift function: @convention(swift),
  /// @escaping, non-throwing, non-differentiable.
  ASTExtInfoBuilder()
      : ASTExtInfoBuilder(Representation::Swift, false, false, Type(),
                          DifferentiabilityKind::NonDifferentiable, nullptr,
                          FunctionTypeIsolation::forNonIsolated(),
                          {} /* LifetimeDependenceInfo */,
                          false /*sendingResult*/,
                          std::nullopt /*executionSemantics*/) {}

  // Constructor for polymorphic type.
  ASTExtInfoBuilder(Representation rep, bool throws, Type thrownError)
      : ASTExtInfoBuilder(rep, false, throws, thrownError,
                          DifferentiabilityKind::NonDifferentiable, nullptr,
                          FunctionTypeIsolation::forNonIsolated(),
                          {} /* LifetimeDependenceInfo */,
                          false /*sendingResult*/,
                          std::nullopt /*executionSemantics*/) {}

  // Constructor with almost no defaults.
  ASTExtInfoBuilder(Representation rep, bool isNoEscape, bool throws,
                    Type thrownError, DifferentiabilityKind diffKind,
                    const clang::Type *type, FunctionTypeIsolation isolation,
                    ArrayRef<LifetimeDependenceInfo> lifetimeDependencies,
                    bool sendingResult,
                    std::optional<ExecutionSemantics> executionSemantics)
      : ASTExtInfoBuilder(ASTExtInfoStorage(
            ((unsigned)rep) | (isNoEscape ? NoEscapeMask : 0) |
                (throws ? ThrowsMask : 0) |
                (((unsigned)diffKind << DifferentiabilityMaskOffset) &
                 DifferentiabilityMask) |
                (unsigned(isolation.getKind()) << IsolationMaskOffset) |
                (sendingResult ? SendingResultMask : 0) |
                (encodeExecutionSemantics(executionSemantics)
                 << ExecutionSemanticsMaskOffset),
            ClangTypeInfo(type), isolation.getOpaqueType(), thrownError,
            /*typeDependencies*/ {}, lifetimeDependencies, ScopeSignature())) {}

  /// Check if \c this is well-formed and create an ExtInfo.
  ASTExtInfo build() const;
}; // end ASTExtInfoBuilder

// MARK: - ASTExtInfo
/// Calling convention and related information for AnyFunctionType + subclasses.
///
/// New instances can be made from existing instances via \c ASTExtInfoBuilder,
/// typically using a code pattern like:
/// \code
/// extInfo.intoBuilder().withX(x).withY(y).build()
/// \endcode
///
/// Each \c withX on an \c ASTExtInfo checks its invariants, and is equivalent
/// to making a builder and calling \c build immediately. To change several
/// properties, chain them on a builder from \c intoBuilder().
class ASTExtInfo : public ASTExtInfoMethods<ASTExtInfo> {
  friend ASTExtInfoMethods<ASTExtInfo>;
  friend ASTExtInfoBuilder;
  friend AnyFunctionType;

  explicit ASTExtInfo(ASTExtInfoStorage storage) : ASTExtInfoMethods(storage) {
    checkInvariants();
  }

  ASTExtInfo(unsigned bits, ClangTypeInfo clangTypeInfo, Type globalActor,
             Type thrownError,
             ArrayRef<ASTExtInfoBuilder::TypeDependency> typeDependencies,
             llvm::ArrayRef<LifetimeDependenceInfo> lifetimeDependenceInfo,
             ScopeSignature scopeSignature)
      : ASTExtInfo(ASTExtInfoStorage(bits, clangTypeInfo, globalActor,
                                     thrownError, typeDependencies,
                                     lifetimeDependenceInfo, scopeSignature)) {}

public:
  /// An ExtInfo for a typical Swift function: @convention(swift), @escaping,
  /// non-throwing, non-differentiable.
  ASTExtInfo() : ASTExtInfo(ASTExtInfoBuilder()) {}

  /// Create a builder with the same state as \c this.
  ASTExtInfoBuilder intoBuilder() const { return ASTExtInfoBuilder(*this); }
}; // end ASTExtInfo

// MARK: - SILFunctionLanguage

/// A language-level calling convention.
enum class SILFunctionLanguage : uint8_t {
  /// A variation of the Swift calling convention.
  Swift = 0,

  /// A variation of the C calling convention.
  C,
};

/// Map a SIL function representation to the base language calling convention
/// it uses.
constexpr
SILFunctionLanguage getSILFunctionLanguage(SILFunctionTypeRepresentation rep) {
  switch (rep) {
  case SILFunctionTypeRepresentation::ObjCMethod:
  case SILFunctionTypeRepresentation::CFunctionPointer:
  case SILFunctionTypeRepresentation::Block:
  case SILFunctionTypeRepresentation::COMMethod:
  case SILFunctionTypeRepresentation::CXXMethod:
    return SILFunctionLanguage::C;
  case SILFunctionTypeRepresentation::Thick:
  case SILFunctionTypeRepresentation::Thin:
  case SILFunctionTypeRepresentation::Method:
  case SILFunctionTypeRepresentation::WitnessMethod:
  case SILFunctionTypeRepresentation::Closure:
  case SILFunctionTypeRepresentation::KeyPathAccessorGetter:
  case SILFunctionTypeRepresentation::KeyPathAccessorSetter:
  case SILFunctionTypeRepresentation::KeyPathAccessorEquals:
  case SILFunctionTypeRepresentation::KeyPathAccessorHash:
    return SILFunctionLanguage::Swift;
  }

  llvm_unreachable("Unhandled SILFunctionTypeRepresentation in switch.");
}

// MARK: - SILExtInfoStorage
/// The fields and getters for \c SILExtInfo or \c SILExtInfoBuilder.
class SILExtInfoStorage {
  friend SILFunctionType;
  friend SILExtInfoBuilder;
  friend SILExtInfo;
  template <typename Derived>
  friend class SILExtInfoMethods;

  // If bits are added or removed, then TypeBase::SILFunctionTypeBits
  // and NumMaskBits must be updated, and they must match.

  //   |representation|pseudogeneric| noescape | concurrent | async
  //   |    0 .. 4    |      5      |     6    |     7      |   8
  //   |differentiability|unimplementable|erased isolation|nonisolated(nonsending)|
  //   |     9 .. 11     |      12       |      13        |    14                 |
  //   | execution_semantics |
  //   |       15 .. 16      |
  enum : unsigned {
    RepresentationMask = 0x1F << 0,
    PseudogenericMask = 1 << 5,
    NoEscapeMask = 1 << 6,
    SendableMask = 1 << 7,
    AsyncMask = 1 << 8,
    DifferentiabilityMaskOffset = 9,
    DifferentiabilityMask = 0x7 << DifferentiabilityMaskOffset,
    UnimplementableMask = 1 << 12,
    ErasedIsolationMask = 1 << 13,
    NonisolatedNonsendingIsolationMask = 1 << 14,
    ExecutionSemanticsMaskOffset = 15,
    ExecutionSemanticsMask = 0x3 << ExecutionSemanticsMaskOffset,
    NumMaskBits = 17
  };

  unsigned bits; // Naturally sized for speed.

  ClangTypeInfo clangTypeInfo;

  ArrayRef<LifetimeDependenceInfo> lifetimeDependencies;

  using Language = SILFunctionLanguage;
  using Representation = SILFunctionTypeRepresentation;

  SILExtInfoStorage(unsigned bits, ClangTypeInfo clangTypeInfo,
                    ArrayRef<LifetimeDependenceInfo> lifetimeDependencies)
      : bits(bits), clangTypeInfo(clangTypeInfo.getCanonical()),
        lifetimeDependencies(lifetimeDependencies) {}

  static unsigned makeBits(Representation rep, bool isPseudogeneric,
                           bool isNoEscape, bool isSendable, bool isAsync,
                           bool isUnimplementable,
                           std::optional<ExecutionSemantics> executionSemantics,
                           SILFunctionTypeIsolation isolation,
                           DifferentiabilityKind diffKind) {
    return ((unsigned)rep) | (isPseudogeneric ? PseudogenericMask : 0) |
           (isNoEscape ? NoEscapeMask : 0) | (isSendable ? SendableMask : 0) |
           (isAsync ? AsyncMask : 0) |
           (isUnimplementable ? UnimplementableMask : 0) |
           (encodeExecutionSemantics(executionSemantics)
            << ExecutionSemanticsMaskOffset) |
           (isolation.isNonisolatedNonsending()
                ? NonisolatedNonsendingIsolationMask
                : 0) |
           (isolation.isErased() ? ErasedIsolationMask : 0) |
           (((unsigned)diffKind << DifferentiabilityMaskOffset) &
            DifferentiabilityMask);
  }

  constexpr unsigned getBits() const { return bits; }

  template <unsigned Mask>
  void setBits(unsigned value) {
    bits = (bits & ~Mask) | (value << llvm::countr_zero_constexpr(Mask));
  }

protected:
  void checkInvariants() const;

public:
  /// What is the abstract representation of this function value?
  constexpr Representation getRepresentation() const {
    return Representation(bits & RepresentationMask);
  }

  constexpr Language getLanguage() const {
    return getSILFunctionLanguage(getRepresentation());
  }

  /// Is this function pseudo-generic?  A pseudo-generic function
  /// is not permitted to dynamically depend on its type arguments.
  constexpr bool isPseudogeneric() const { return bits & PseudogenericMask; }

  // Is this function guaranteed to be no-escape by the type system?
  constexpr bool isNoEscape() const { return bits & NoEscapeMask; }

  constexpr bool isSendable() const { return bits & SendableMask; }

  constexpr bool isAsync() const { return bits & AsyncMask; }

  constexpr DifferentiabilityKind getDifferentiabilityKind() const {
    return DifferentiabilityKind((bits & DifferentiabilityMask) >>
                                 DifferentiabilityMaskOffset);
  }

  constexpr bool isDifferentiable() const {
    return getDifferentiabilityKind() !=
           DifferentiabilityKind::NonDifferentiable;
  }

  constexpr bool isUnimplementable() const {
    return bits & UnimplementableMask;
  }

  constexpr std::optional<ExecutionSemantics> getExecutionSemantics() const {
    return decodeExecutionSemantics((bits & ExecutionSemanticsMask) >>
                                    ExecutionSemanticsMaskOffset);
  }

  /// Returns true if values of this function type can be called at most once.
  /// This is true for function types that may either be called exactly once or
  /// at most once.
  constexpr bool hasCalledAtMostOnceSemantics() const {
    return getExecutionSemantics().has_value();
  }

  /// Returns true if values of this function type must be called exactly
  /// once, which is true only for exactly-once function types.
  constexpr bool isCalledOnce() const {
    return getExecutionSemantics() == ExecutionSemantics::Once;
  }

  /// Returns true if values of this function type can't be copied.
  constexpr bool isNoncopyable() const {
    return getSuppressedInvertibleProtocols(getExecutionSemantics())
        .contains(InvertibleProtocolKind::Copyable);
  }

  /// Returns true if values of this function type can't be destroyed
  /// implicitly.
  constexpr bool isNondeinitable() const {
    return getSuppressedInvertibleProtocols(getExecutionSemantics())
        .contains(InvertibleProtocolKind::Deinitable);
  }

  /// Returns true if calling a value of this function type consumes the value.
  constexpr bool isCallConsuming() const {
    return hasCalledAtMostOnceSemantics();
  }

  /// Does this function type have nonisolated(nonsending) isolation
  /// (i.e. is it the lowering of an nonisolated(nonsending) function type)?
  constexpr bool hasNonisolatedNonsendingIsolation() const {
    return bits & NonisolatedNonsendingIsolationMask;
  }

  /// Does this function type have erased isolation (i.e. is it the
  /// lowering of an @isolated(any) function type)?
  constexpr bool hasErasedIsolation() const {
    return bits & ErasedIsolationMask;
  }

  SILFunctionTypeIsolation getIsolation() const {
    if (hasNonisolatedNonsendingIsolation())
      return SILFunctionTypeIsolation::forNonisolatedNonsending();
    if (hasErasedIsolation())
      return SILFunctionTypeIsolation::forErased();
    return SILFunctionTypeIsolation::forUnknown();
  }

  /// Get the underlying ClangTypeInfo value.
  ClangTypeInfo getClangTypeInfo() const { return clangTypeInfo; }

  ArrayRef<LifetimeDependenceInfo> getLifetimeDependencies() const {
    return lifetimeDependencies;
  }

  constexpr bool hasSelfParam() const {
    switch (getRepresentation()) {
    case Representation::Thick:
    case Representation::Block:
    case Representation::Thin:
    case Representation::CFunctionPointer:
    case Representation::Closure:
    case Representation::KeyPathAccessorGetter:
    case Representation::KeyPathAccessorSetter:
    case Representation::KeyPathAccessorEquals:
    case Representation::KeyPathAccessorHash:
      return false;
    case Representation::ObjCMethod:
    case Representation::Method:
    case Representation::WitnessMethod:
    case Representation::COMMethod:
    case SILFunctionTypeRepresentation::CXXMethod:
      return true;
    }
    llvm_unreachable("Unhandled Representation in switch.");
  }

  /// True if the function representation carries context.
  constexpr bool hasContext() const {
    switch (getRepresentation()) {
    case Representation::Thick:
    case Representation::Block:
      return true;
    case Representation::Thin:
    case Representation::CFunctionPointer:
    case Representation::ObjCMethod:
    case Representation::Method:
    case Representation::WitnessMethod:
    case Representation::Closure:
    case Representation::COMMethod:
    case SILFunctionTypeRepresentation::CXXMethod:
    case Representation::KeyPathAccessorGetter:
    case Representation::KeyPathAccessorSetter:
    case Representation::KeyPathAccessorEquals:
    case Representation::KeyPathAccessorHash:
      return false;
    }
    llvm_unreachable("Unhandled Representation in switch.");
  }

  void Profile(llvm::FoldingSetNodeID &ID) const {
    ID.AddInteger(bits);
    ID.AddPointer(clangTypeInfo.getType());
    for (auto info : lifetimeDependencies) {
      info.Profile(ID);
    }
  }
}; // end SILExtInfoStorage

// MARK: - SILExtInfoMethods
/// The \c withX methods of \c SILExtInfoBuilder and \c SILExtInfo. Each
/// returns a copy of \p Derived with one property changed.
template <typename Derived>
class SILExtInfoMethods : public SILExtInfoStorage {
protected:
  explicit SILExtInfoMethods(SILExtInfoStorage storage)
      : SILExtInfoStorage(storage) {}

private:
  // TODO: Share withBits, withField, setBits implementation with ASTExtInfo by
  // moving to FlagSet.
  template <unsigned Mask>
  Derived withBits(unsigned value) const {
    SILExtInfoStorage result = *this;
    result.setBits<Mask>(value);
    return Derived(result);
  }

  template <auto Field, typename T>
  Derived withField(T value) const {
    SILExtInfoStorage result = *this;
    result.*Field = value;
    return Derived(result);
  }

public:
  // Note that we don't have setters. That is by design, use
  // the following with methods instead of mutating these objects.
  [[nodiscard]]
  Derived withRepresentation(Representation rep) const {
    SILExtInfoStorage result = *this;
    result.setBits<RepresentationMask>(unsigned(rep));
    if (!shouldStoreClangType(rep))
      result.clangTypeInfo = ClangTypeInfo();
    return Derived(result);
  }
  [[nodiscard]]
  Derived withIsPseudogeneric(bool isPseudogeneric = true) const {
    return withBits<PseudogenericMask>(isPseudogeneric);
  }
  [[nodiscard]]
  Derived withNoEscape(bool noEscape = true) const {
    return withBits<NoEscapeMask>(noEscape);
  }
  [[nodiscard]]
  Derived withSendable(bool isSendable = true) const {
    return withBits<SendableMask>(isSendable);
  }

  [[nodiscard]]
  Derived withAsync(bool isAsync = true) const {
    return withBits<AsyncMask>(isAsync);
  }

  [[nodiscard]]
  Derived withNonisolatedNonsending(bool isolated = true) const {
    return withBits<NonisolatedNonsendingIsolationMask>(isolated);
  }

  [[nodiscard]] Derived withExecutionSemantics(
      std::optional<ExecutionSemantics> executionSemantics) const {
    return withBits<ExecutionSemanticsMask>(
        encodeExecutionSemantics(executionSemantics));
  }

  [[nodiscard]]
  Derived withErasedIsolation(bool erased = true) const {
    return withBits<ErasedIsolationMask>(erased);
  }
  [[nodiscard]]
  Derived withIsolation(SILFunctionTypeIsolation isolation) const {
    switch (isolation.getKind()) {
    case SILFunctionTypeIsolation::Unknown:
      return static_cast<const Derived &>(*this);
    case SILFunctionTypeIsolation::NonisolatedNonsending:
      return withNonisolatedNonsending(true);
    case SILFunctionTypeIsolation::Erased:
      return withErasedIsolation(true);
    }
    llvm_unreachable("bad kind");
  }
  [[nodiscard]]
  Derived withUnimplementable(bool isUnimplementable = true) const {
    return withBits<UnimplementableMask>(isUnimplementable);
  }

  [[nodiscard]]
  Derived
  withDifferentiabilityKind(DifferentiabilityKind differentiability) const {
    return withBits<DifferentiabilityMask>(unsigned(differentiability));
  }
  [[nodiscard]]
  Derived withClangFunctionType(const clang::Type *type) const {
    return withField<&SILExtInfoStorage::clangTypeInfo>(
        ClangTypeInfo(type).getCanonical());
  }

  /// \p lifetimeDependencies should be arena allocated and not a temporary
  /// Function types are allocated on the are arena and their ExtInfo should be
  /// valid throughout their lifetime.
  [[nodiscard]] Derived withLifetimeDependencies(
      ArrayRef<LifetimeDependenceInfo> lifetimeDependenceInfo) const {
    return withField<&SILExtInfoStorage::lifetimeDependencies>(
        lifetimeDependenceInfo);
  }

  [[nodiscard]] Derived withLifetimeDependencies(
      SmallVectorImpl<LifetimeDependenceInfo> lifetimeDependencies) const =
      delete;

  bool isEqualTo(Derived other, bool useClangTypes) const {
    return bits == other.bits &&
           (useClangTypes ? (clangTypeInfo == other.clangTypeInfo) : true);
  }
}; // end SILExtInfoMethods

// MARK: - SILExtInfoBuilder
/// A builder type for creating an \c SILExtInfo.
///
/// The main API public includes the \c withXYZ and \p build() methods.
class SILExtInfoBuilder : public SILExtInfoMethods<SILExtInfoBuilder> {
  friend SILExtInfoMethods<SILExtInfoBuilder>;
  friend SILExtInfo;

  explicit SILExtInfoBuilder(SILExtInfoStorage storage)
      : SILExtInfoMethods(storage) {}

public:
  /// An ExtInfoBuilder for a typical Swift function: thick, @escaping,
  /// non-pseudogeneric, non-differentiable.
  SILExtInfoBuilder()
      : SILExtInfoBuilder(SILExtInfoStorage(
            makeBits(SILFunctionTypeRepresentation::Thick, false, false, false,
                     false, false, std::nullopt,
                     SILFunctionTypeIsolation::forUnknown(),
                     DifferentiabilityKind::NonDifferentiable),
            ClangTypeInfo(nullptr),
            /*LifetimeDependenceInfo*/ {})) {}

  SILExtInfoBuilder(Representation rep, bool isPseudogeneric, bool isNoEscape,
                    bool isSendable, bool isAsync, bool isUnimplementable,
                    std::optional<ExecutionSemantics> executionSemantics,
                    SILFunctionTypeIsolation isolation,
                    DifferentiabilityKind diffKind, const clang::Type *type,
                    ArrayRef<LifetimeDependenceInfo> lifetimeDependenceInfo)
      : SILExtInfoBuilder(
            SILExtInfoStorage(makeBits(rep, isPseudogeneric, isNoEscape,
                                       isSendable, isAsync, isUnimplementable,
                                       executionSemantics, isolation, diffKind),
                              ClangTypeInfo(type), lifetimeDependenceInfo)) {}

  // Constructor for polymorphic type.
  SILExtInfoBuilder(ASTExtInfoBuilder info, bool isPseudogeneric)
      : SILExtInfoBuilder(SILExtInfoStorage(
            makeBits(info.getSILRepresentation(), isPseudogeneric,
                     info.isNoEscape(), info.isSendable(), info.isAsync(),
                     /*unimplementable*/ false, info.getExecutionSemantics(),
                     SILFunctionTypeIsolation::fromAST(info.getIsolation()),
                     info.getDifferentiabilityKind()),
            info.getClangTypeInfo(), info.getLifetimeDependencies())) {}

  /// Check if \c this is well-formed and create an ExtInfo.
  SILExtInfo build() const;
}; // end SILExtInfoBuilder

// MARK: - SILExtInfo
/// Calling convention information for SILFunctionType.
///
/// New instances can be made from existing instances via \c SILExtInfoBuilder,
/// typically using a code pattern like:
/// \code
/// extInfo.intoBuilder().withX(x).withY(y).build()
/// \endcode
///
/// Each \c withX on a \c SILExtInfo checks its invariants, and is equivalent
/// to making a builder and calling \c build immediately. To change several
/// properties, chain them on a builder from \c intoBuilder().
class SILExtInfo : public SILExtInfoMethods<SILExtInfo> {
  friend SILExtInfoMethods<SILExtInfo>;
  friend SILExtInfoBuilder;
  friend SILFunctionType;

  explicit SILExtInfo(SILExtInfoStorage storage) : SILExtInfoMethods(storage) {
    checkInvariants();
  }

  SILExtInfo(unsigned bits, ClangTypeInfo clangTypeInfo,
             llvm::ArrayRef<LifetimeDependenceInfo> lifetimeDependencies)
      : SILExtInfo(
            SILExtInfoStorage(bits, clangTypeInfo, lifetimeDependencies)) {}

public:
  /// An ExtInfo for a typical Swift function: thick, @escaping,
  /// non-pseudogeneric, non-differentiable.
  SILExtInfo() : SILExtInfo(SILExtInfoBuilder()) {}

  SILExtInfo(ASTExtInfo info, bool isPseudogeneric)
      : SILExtInfo(SILExtInfoBuilder(info.intoBuilder(), isPseudogeneric)) {}

  /// A default ExtInfo but with a Thin convention.
  static SILExtInfo getThin() {
    return SILExtInfoBuilder(SILExtInfoBuilder::Representation::Thin, false,
                             false, false, false, false, std::nullopt,
                             SILFunctionTypeIsolation::forUnknown(),
                             DifferentiabilityKind::NonDifferentiable, nullptr,
                             {})
        .build();
  }

  /// Create a builder with the same state as \c this.
  SILExtInfoBuilder intoBuilder() const { return SILExtInfoBuilder(*this); }

  std::optional<UnexpectedClangTypeError> checkClangType() const;
};

/// Helper function to obtain the useClangTypes parameter for checking equality
/// of ExtInfos.
///
/// Typically, the argument will be a function type which was used to obtain one
/// of the ExtInfos.
template <typename HasContext> bool useClangTypes(HasContext hasContext) {
  return hasContext->getASTContext().LangOpts.UseClangFunctionTypes;
}

} // end namespace swift

#endif // SWIFT_EXTINFO_H
