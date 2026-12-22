//===--- AvailabilityDomain.h - Swift Availability Domains ------*- C++ -*-===//
//
// This source file is part of the Swift.org open source project
//
// Copyright (c) 2024 - 2025 Apple Inc. and the Swift project authors
// Licensed under Apache License v2.0 with Runtime Library Exception
//
// See https://swift.org/LICENSE.txt for license information
// See https://swift.org/CONTRIBUTORS.txt for the list of Swift project authors
//
//===----------------------------------------------------------------------===//
//
// This file defines the AvailabilityDomain class, which represents a domain
// for which availability can be checked.
//
//===----------------------------------------------------------------------===//

#ifndef SWIFT_AST_AVAILABILITY_DOMAIN_H
#define SWIFT_AST_AVAILABILITY_DOMAIN_H

#include "swift/AST/ASTAllocated.h"
#include "swift/AST/AvailabilityRange.h"
#include "swift/AST/Identifier.h"
#include "swift/AST/PlatformKindUtils.h"
#include "swift/AST/TypeAlignments.h"
#include "swift/Basic/Assertions.h"
#include "swift/Basic/LLVM.h"
#include "swift/Basic/SourceLoc.h"
#include "llvm/ADT/FoldingSet.h"
#include "llvm/ADT/PointerEmbeddedInt.h"
#include "llvm/ADT/PointerUnion.h"
#include "llvm/Support/raw_ostream.h"

namespace swift {
class ASTContext;
class AvailabilityDomainAndRange;
class CustomAvailabilityDomain;
class DeclContext;
class FuncDecl;
class ModuleDecl;
class ValueDecl;

/// Discriminates whether a version tuple represents the `introduced:`,
/// `deprecated:`, or `obsoleted:` version of an `@available` attribute.
enum class AvailabilityVersionKind {
  Introduced,
  Deprecated,
  Obsoleted,
};

/// Represents a dimension of availability (e.g. macOS platform or Swift
/// language mode). The `Swift` domain is the bottom element of a lattice
/// containing the platform domains representing ABI stable platforms like
/// `macOS` and `iOS`:
///
///      *────────Swift──────SwiftLang──────Windows──...
///  (universal)    │           Mode
///                 │
///             anyAppleOS
///        ┌──────┬─┴──┬──────────────┐
///        │      │    │              │
///     watchOS macOS tvOS           iOS
///        │      │    │       ┌──────┼───────────┐
///     watchOS macOS tvOS     │      │           │
///     AppExt AppExt AppExt iOS   visionOS   macCatalyst
///                         AppExt    │           │
///                                visionOS   macCatalyst
///                                 AppExt      AppExt
///
class AvailabilityDomain final {
public:
  enum class Kind : uint8_t {
    /// The root availability domain. This is used for declarations that are
    /// universally unavailable or deprecated, for example.
    Universal,

    /// Represents availability with respect to Swift language mode.
    SwiftLanguageMode,

    /// Represents availability with respect to the Swift runtime when it is not
    /// built-in to the target platform.
    StandaloneSwiftRuntime,

    /// Represents PackageDescription availability.
    PackageDescription,

    /// Represents Embedded Swift availability.
    Embedded,

    /// Represents availability for a specific operating system platform.
    Platform,

    /// Represents availability for an arbitrary domain that is defined at
    /// compile time by a module.
    Custom,
  };

private:
  friend struct llvm::PointerLikeTypeTraits<AvailabilityDomain>;
  friend struct llvm::DenseMapInfo<AvailabilityDomain>;

  /// For a subset of domain kinds, all the information needed to represent the
  /// domain can be encapsulated inline in this class.
  class InlineDomain {
    Kind kind;
    /// The platform of a `Kind::Platform` domain. Every other kind stores a
    /// placeholder that `getPlatform()` never hands out, since `kind`
    /// discriminates whether this field is meaningful.
    PlatformKind platform;

  public:
    using IntReprType = uint32_t;
    enum : uintptr_t {
      SpareBits = 8,
      ReprBits = sizeof(IntReprType) * CHAR_BIT - SpareBits,
      KindShift = ReprBits - sizeof(Kind) * CHAR_BIT,
      PlatformShift = KindShift - sizeof(PlatformKind) * CHAR_BIT,
    };

    InlineDomain(Kind kind, std::optional<PlatformKind> platform)
        : kind(kind),
          // A placeholder is needed for the kinds that have no platform. Any
          // valid enumerator will do, since `getPlatform()` gates on `kind`.
          platform(platform.value_or(PlatformKind{})) {
      DEBUG_ASSERT(platform.has_value() == (kind == Kind::Platform));
    };
    InlineDomain(IntReprType value)
        : kind(static_cast<Kind>(value >> KindShift)),
          platform(static_cast<PlatformKind>(value >> PlatformShift)) {}

    /// Serializes the domain into an integer value that must be smaller than a
    /// a pointer.
    IntReprType asInteger() const {
      return static_cast<IntReprType>(kind) << KindShift |
             static_cast<IntReprType>(platform) << PlatformShift;
    }

    Kind getKind() const { return kind; }

    std::optional<PlatformKind> getPlatform() const {
      if (kind != Kind::Platform)
        return std::nullopt;

      return platform;
    }
  };

  using InlineDomainPtr =
      llvm::PointerEmbeddedInt<uint32_t, InlineDomain::ReprBits>;
  using Storage =
      llvm::PointerUnion<const CustomAvailabilityDomain *, InlineDomainPtr>;
  Storage storage;

  AvailabilityDomain(Kind kind)
      : storage(InlineDomain(kind, std::nullopt).asInteger()) {
    DEBUG_ASSERT(kind != Kind::Platform);
  };

  AvailabilityDomain(PlatformKind platform)
      : storage(InlineDomain(Kind::Platform, platform).asInteger()) {};

  AvailabilityDomain(const CustomAvailabilityDomain *domain)
      : storage(domain) {};

  AvailabilityDomain(Storage storage) : storage(storage) {};

  std::optional<InlineDomain> getInlineDomain() const {
    return isa<InlineDomainPtr>(storage)
               ? static_cast<std::optional<InlineDomain>>(
                     cast<InlineDomainPtr>(storage))
               : std::nullopt;
  }

  std::optional<AvailabilityDomain>
  getRemappedDomainOrNull(const ASTContext &ctx) const;

  AvailabilityRange getRemappedRange(AvailabilityDomain toDomain,
                                     const llvm::VersionTuple &version,
                                     AvailabilityVersionKind versionKind,
                                     const ASTContext &ctx) const;

public:
  AvailabilityDomain() {}

  static AvailabilityDomain forUniversal() {
    return AvailabilityDomain(Kind::Universal);
  }

  static AvailabilityDomain forPlatform(PlatformKind platformKind) {
    return AvailabilityDomain(platformKind);
  }

  static AvailabilityDomain forSwiftLanguageMode() {
    return AvailabilityDomain(Kind::SwiftLanguageMode);
  }

  static AvailabilityDomain forStandaloneSwiftRuntime() {
    return AvailabilityDomain(Kind::StandaloneSwiftRuntime);
  }

  static AvailabilityDomain forPackageDescription() {
    return AvailabilityDomain(Kind::PackageDescription);
  }

  static AvailabilityDomain forEmbedded() {
    return AvailabilityDomain(Kind::Embedded);
  }

  /// If `decl` represents an availability domain, returns the corresponding
  /// `AvailabilityDomain` value. Otherwise, returns `std::nullopt`.
  static std::optional<AvailabilityDomain> forCustom(ValueDecl *decl);

  static AvailabilityDomain forCustom(const CustomAvailabilityDomain *domain) {
    return AvailabilityDomain(domain);
  }

  /// Returns the built-in availability domain identified by the given string.
  static std::optional<AvailabilityDomain>
  builtinDomainForString(StringRef string, const DeclContext *declContext);

  static AvailabilityDomain fromOpaque(void *opaque) {
    return AvailabilityDomain(Storage::getFromOpaqueValue(opaque));
  }

  void *getOpaqueValue() const { return storage.getOpaqueValue(); }

  Kind getKind() const {
    if (auto inlineDomain = getInlineDomain())
      return inlineDomain->getKind();

    return Kind::Custom;
  }

  bool isUniversal() const { return getKind() == Kind::Universal; }

  bool isPlatform() const { return getKind() == Kind::Platform; }

  bool isSwiftLanguageMode() const {
    return getKind() == Kind::SwiftLanguageMode;
  }

  bool isStandaloneSwiftRuntime() const {
    return getKind() == Kind::StandaloneSwiftRuntime;
  }

  bool isPackageDescription() const {
    return getKind() == Kind::PackageDescription;
  }

  bool isEmbedded() const { return getKind() == Kind::Embedded; }

  bool isCustom() const { return getKind() == Kind::Custom; }

  /// Returns the platform for this domain, or `nullopt` if this is not a
  /// platform domain.
  std::optional<PlatformKind> getPlatformKind() const {
    if (auto inlineDomain = getInlineDomain())
      return inlineDomain->getPlatform();

    return std::nullopt;
  }

  /// If the domain represents a user-defined domain, returns the metadata for
  /// the domain. Returns `nullptr` otherwise.
  const CustomAvailabilityDomain *getCustomDomain() const {
    if (isCustom())
      return cast<const CustomAvailabilityDomain *>(storage);
    return nullptr;
  }

  /// Returns true if availability for this domain can be specified in terms of
  /// version ranges.
  bool isVersioned() const;

  /// Returns true if the given version is a valid version number for this
  /// domain. It is an error to call this on an un-versioned domain.
  bool isVersionValid(const llvm::VersionTuple &version) const;

  /// Returns true if availability of the domain can be refined using
  /// `@available` attributes and `if #available` queries. If not, then the
  /// domain's availability is fixed by compilation settings. For example,
  /// macOS platform availability supports contextual refinement, whereas Swift
  /// language availability does not.
  bool supportsContextRefinement() const;

  /// Returns true if the domain supports `#available`/`#unavailable` queries.
  bool supportsQueries() const;

  /// Returns true if this domain is considered active in the current
  /// compilation context.
  bool isActive(const ASTContext &ctx, bool forTargetVariant = false) const;

  /// Returns true if this domain is a platform domain and is considered active
  /// in the current compilation context.
  bool isActivePlatform(const ASTContext &ctx,
                        bool forTargetVariant = false) const;

  /// Returns true if availability in this domain must be specified alone in
  /// `@available` attributes and `if #available` queries.
  bool mustBeSpecifiedAlone() const;

  /// Returns the domain's minimum available range for type checking. For
  /// example, for the domain of the platform that compilation is targeting,
  /// this version is specified with the `-target` option. For the Swift
  /// language domain, it is specified with the `-swift-version` option. Returns
  /// `std::nullopt` for domains which have don't have a "deployment target".
  std::optional<AvailabilityRange>
  getDeploymentRange(const ASTContext &ctx) const;

  /// Returns the string to use in diagnostics to identify the domain. May
  /// return an empty string.
  llvm::StringRef getNameForDiagnostics() const;

  /// Returns the string to use when printing an `@available` attribute.
  llvm::StringRef getNameForAttributePrinting() const;

  /// Returns the decl that represents the domain, or `nullptr` if the domain
  /// does not have a decl.
  ValueDecl *getDecl() const;

  /// Returns the module that the domain belongs to, if it is a custom domain.
  ModuleDecl *getModule() const;

  /// Returns true if availability in `other` is a subset of availability in
  /// this domain or `this == other`.
  bool contains(const AvailabilityDomain &other) const;

  /// Returns true if availability in `other` is a subset of availability in
  /// this domain and `this != other`.
  bool isSupersetOf(const AvailabilityDomain &other) const;

  /// Returns true if availability in `other` is a subset of availability in
  /// this domain or vice-versa, or `this == other`.
  bool isRelated(const AvailabilityDomain &other) const;

  /// Returns true for domains that are not contained by any domain other than
  /// the universal domain.
  bool isRoot() const;

  /// Returns the root availability domain that contains this domain (see
  /// `isRoot()`). For example, macCatalyst and visionOS are both ultimately
  /// descendants of the iOS domain.
  AvailabilityDomain getRootDomain() const;

  /// Returns the canonical domain that versions in this domain must be remapped
  /// to before making availability comparisons in the current compilation
  /// context.
  const AvailabilityDomain getRemappedDomain(const ASTContext &ctx) const {
    auto remappedDomain = getRemappedDomainOrNull(ctx);
    return remappedDomain ? *remappedDomain : *this;
  }

  /// Converts the domain and the given version into a canonical domain and
  /// range that can be used for availability comparisons in the current current
  /// compilation context. If no conversion is necessary or possible, the domain
  /// and range are returned unmodified.
  AvailabilityDomainAndRange
  getRemappedDomainAndRange(const llvm::VersionTuple &version,
                            AvailabilityVersionKind versionKind,
                            const ASTContext &ctx) const;

  /// Returns true if \p version in this domain must be remapped to be
  /// compared with versions in \p toDomain, which must be contained by this
  /// domain.
  bool requiresVersionRemapping(AvailabilityDomain toDomain,
                                const llvm::VersionTuple &version) const;

  /// Returns true for a domain that is permanently always available, and
  /// therefore availability restrictions in the domain are effectively the same
  /// as restrictions in the `*` domain. This is used to diagnose unnecessary
  /// `@available` attributes and `if #available` statements.
  bool isPermanentlyAlwaysEnabled() const;

  bool operator==(const AvailabilityDomain &other) const {
    return storage.getOpaqueValue() == other.storage.getOpaqueValue();
  }

  bool operator!=(const AvailabilityDomain &other) const {
    return !(*this == other);
  }

  friend bool operator<(const AvailabilityDomain &lhs,
                        const AvailabilityDomain &rhs) {
    return lhs.storage.getOpaqueValue() < rhs.storage.getOpaqueValue();
  }

  void Profile(llvm::FoldingSetNodeID &ID) const {
    ID.AddPointer(getOpaqueValue());
  }

  void print(llvm::raw_ostream &os) const;

private:
  friend class AvailabilityDomainOrIdentifier;

  AvailabilityDomain copy(ASTContext &ctx) const;
};

inline void simple_display(llvm::raw_ostream &os,
                           const AvailabilityDomain &domain) {
  domain.print(os);
}

/// A comparator that implements a stable, total ordering on
/// `AvailabilityDomain` that can be used for sorting in contexts where the
/// result must be stable and deterministic across compilations.
struct StableAvailabilityDomainComparator {
  bool operator()(const AvailabilityDomain &lhs,
                  const AvailabilityDomain &rhs) const;
};

/// Represents an availability domain that has been defined in a module.
class alignas(1 << CustomAvailabilityDomainAlignInBits) CustomAvailabilityDomain
    : public llvm::FoldingSetNode {
public:
  enum class Kind : uint8_t {
    /// A domain that is known to be enabled at compile time.
    Enabled,
    /// A domain that is known to be enabled at compile time and is also assumed
    /// to be enabled for all deployments.
    AlwaysEnabled,
    /// A domain that is known to be disabled at compile time.
    Disabled,
    /// A domain with an enablement state that must be queried at runtime.
    Dynamic,
  };

private:
  Identifier name;
  ModuleDecl *mod;
  ValueDecl *decl;
  FuncDecl *predicateFunc;
  Identifier predicateSymbol;
  Kind kind;
  bool versioned;

  struct {
    /// Whether the "isPermanentlyEnabled" bit has been computed yet.
    unsigned isPermanentlyEnabledComputed : 1;
    /// Whether the domain is permanently enabled, which makes constraints in
    /// the domain equivalent to those in the `*` domain.
    unsigned isPermanentlyEnabled : 1;
  } flags = {};

  friend class IsCustomAvailabilityDomainPermanentlyEnabled;

  CustomAvailabilityDomain(Identifier name, Kind kind, ModuleDecl *mod,
                           ValueDecl *decl, FuncDecl *predicateFunc,
                           bool versioned, Identifier predicateSymbol);

public:
  /// Returns the domain named `name` in `mod`. If `versioned` is true, the
  /// domain must be `Dynamic`. A `Dynamic` domain may be queried at runtime by
  /// calling the C function named `predicateSymbol`.
  static const CustomAvailabilityDomain *
  get(StringRef name, Kind kind, ModuleDecl *mod, ValueDecl *decl,
      FuncDecl *predicateFunc, const ASTContext &ctx, bool versioned = false,
      StringRef predicateSymbol = StringRef());

  Identifier getName() const { return name; }
  Kind getKind() const { return kind; }
  ModuleDecl *getModule() const { return mod; }
  ValueDecl *getDecl() const { return decl; }

  /// Returns true if availability in the domain is specified in terms of
  /// version ranges.
  bool isVersioned() const { return versioned; }

  /// Returns the function that should be called at runtime to determine whether
  /// the domain is available, or `nullptr` if the domain's availability is not
  /// determined at runtime.
  FuncDecl *getPredicateFunc() const { return predicateFunc; }

  /// Returns the name of the C function that should be called at runtime to
  /// determine whether the domain is available, or an empty identifier if
  /// there isn't one. For a versioned domain, the function takes the major,
  /// minor, and patch components of a version as arguments and returns a
  /// nonzero `int` if the domain is available at that version. Otherwise, the
  /// function takes no arguments and returns a nonzero `int` if the domain is
  /// available.
  Identifier getPredicateSymbol() const { return predicateSymbol; }

  /// Uniquing for `ASTContext`.
  static void Profile(llvm::FoldingSetNodeID &ID, Identifier name,
                      ModuleDecl *mod);

  void Profile(llvm::FoldingSetNodeID &ID) const { Profile(ID, name, mod); }
};

inline void simple_display(llvm::raw_ostream &os,
                           const CustomAvailabilityDomain *domain) {
  os << domain->getName();
}

/// Represents either a resolved availability domain or an identifier written
/// in source that has not yet been resolved to a domain.
class AvailabilityDomainOrIdentifier {
  friend struct llvm::PointerLikeTypeTraits<AvailabilityDomainOrIdentifier>;

  using DomainOrIdentifier = llvm::PointerUnion<AvailabilityDomain, Identifier>;

  /// Stores an extra bit representing whether the domain has been resolved.
  using Storage = llvm::PointerIntPair<DomainOrIdentifier, 1, bool>;
  Storage storage;

  AvailabilityDomainOrIdentifier(Storage storage) : storage(storage) {}

  std::optional<AvailabilityDomain>
  lookUpInDeclContext(SourceLoc loc, const DeclContext *declContext) const;

  void setResolved(std::optional<AvailabilityDomain> domain) {
    if (domain)
      storage.setPointer(*domain);
    storage.setInt(true);
  }

public:
  AvailabilityDomainOrIdentifier(Identifier identifier)
      : storage(identifier) {};
  AvailabilityDomainOrIdentifier(AvailabilityDomain domain)
      : storage(domain) {};

  bool isDomain() const {
    return isa<AvailabilityDomain>(storage.getPointer());
  }
  bool isIdentifier() const { return isa<Identifier>(storage.getPointer()); }

  /// Overwrites the existing domain or identifier with the given domain.
  void setDomain(AvailabilityDomain domain) { storage = Storage(domain); }

  /// Returns the resolved domain, or `std::nullopt` if there isn't one.
  std::optional<AvailabilityDomain> getAsDomain() const {
    if (isDomain())
      return cast<AvailabilityDomain>(storage.getPointer());
    return std::nullopt;
  }

  /// Returns the unresolved identifier, or `std::nullopt` if the domain has
  /// been resolved.
  std::optional<Identifier> getAsIdentifier() const {
    if (isIdentifier())
      return cast<Identifier>(storage.getPointer());
    return std::nullopt;
  }

  /// Returns true if either a resolved domain is available or if the attempt
  /// to look up the domain from the identifier was unsuccessful.
  bool isResolved() const { return storage.getInt() || isDomain(); }

  std::optional<AvailabilityDomain>
  resolveInDeclContext(SourceLoc loc, const DeclContext *declContext) {
    // Return the domain directly if already resolved.
    if (isResolved())
      return getAsDomain();

    // Look up the domain and cache the result.
    auto result = lookUpInDeclContext(loc, declContext);
    setResolved(result);
    return result;
  }

  /// Creates a new `AvailabilityDomainOrIdentifier`, defensively copying
  /// members of the original into the given `ASTContext` in case it is
  /// different than the context that the original was created for.
  AvailabilityDomainOrIdentifier copy(ASTContext &ctx) const;

  static AvailabilityDomainOrIdentifier fromOpaque(void *opaque) {
    return AvailabilityDomainOrIdentifier(Storage::getFromOpaqueValue(opaque));
  }

  void *getOpaqueValue() const { return storage.getOpaqueValue(); }

  void print(llvm::raw_ostream &os) const;
};

/// Represents an `AvailabilityRange` paired with the `AvailabilityDomain` that
/// the range applies to.
class AvailabilityDomainAndRange {
  AvailabilityDomain domain;
  AvailabilityRange range;

public:
  AvailabilityDomainAndRange(AvailabilityDomain domain, AvailabilityRange range)
      : domain(domain), range(range) {};

  AvailabilityDomain getDomain() const { return domain; }
  AvailabilityRange getRange() const { return range; }
};

} // end namespace swift

namespace llvm {
using swift::AvailabilityDomain;
using swift::AvailabilityDomainOrIdentifier;

// An AvailabilityDomain is "pointer like".
template <typename T>
struct PointerLikeTypeTraits;
template <>
struct PointerLikeTypeTraits<swift::AvailabilityDomain> {
public:
  static inline void *getAsVoidPointer(AvailabilityDomain domain) {
    return domain.storage.getOpaqueValue();
  }
  static inline swift::AvailabilityDomain getFromVoidPointer(void *P) {
    return AvailabilityDomain::fromOpaque(P);
  }
  enum {
    NumLowBitsAvailable =
        PointerLikeTypeTraits<AvailabilityDomain::Storage>::NumLowBitsAvailable
  };
};

template <>
struct DenseMapInfo<AvailabilityDomain> {
  static inline unsigned getHashValue(AvailabilityDomain domain) {
    return DenseMapInfo<AvailabilityDomain::Storage>::getHashValue(
        domain.storage);
  }
  static bool isEqual(const AvailabilityDomain LHS,
                      const AvailabilityDomain RHS) {
    return LHS == RHS;
  }
};

// An AvailabilityDomainOrIdentifier is "pointer like".
template <typename T>
struct PointerLikeTypeTraits;
template <>
struct PointerLikeTypeTraits<swift::AvailabilityDomainOrIdentifier> {
public:
  static inline void *getAsVoidPointer(AvailabilityDomainOrIdentifier value) {
    return value.storage.getOpaqueValue();
  }
  static inline swift::AvailabilityDomainOrIdentifier
  getFromVoidPointer(void *P) {
    return AvailabilityDomainOrIdentifier::fromOpaque(P);
  }
  enum {
    NumLowBitsAvailable = PointerLikeTypeTraits<
        AvailabilityDomainOrIdentifier::Storage>::NumLowBitsAvailable
  };
};

inline llvm::raw_ostream &operator<<(llvm::raw_ostream &os,
                                     const swift::AvailabilityDomain &domain) {
  domain.print(os);
  return os;
}

} // end namespace llvm

#endif
