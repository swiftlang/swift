//===--- FlagSet.h - Helper class for opaque flag types ---------*- C++ -*-===//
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
// This file defines the FlagSet template, a class which makes it easier to
// define opaque flag types.
//
//===----------------------------------------------------------------------===//

#ifndef SWIFT_BASIC_FLAGSET_H
#define SWIFT_BASIC_FLAGSET_H

#include <type_traits>
#include <assert.h>
#include <climits>

namespace swift {

/// A function that checks a condition, reporting \p message if it's false.
using FlagSetCheck = void (*)(bool condition, const char *message);

namespace flag_set_detail {
constexpr void checkWithAssert(bool condition, const char *) {
  (void)condition;
  assert(condition && "value out of range");
}

template <typename FieldType, unsigned BitWidth>
constexpr FieldType defaultMaxValue() {
  // Templates can't compute the max value of an enum easily. Give enums a
  // sentinel 0, which Field's static assertion rejects, so enum fields must
  // provide a max value.
  if constexpr (std::is_enum<FieldType>::value)
    return FieldType(0);
  else if constexpr (std::is_same<FieldType, bool>::value)
    return true;
  else {
    using Unsigned = std::make_unsigned_t<FieldType>;
    if constexpr (BitWidth >= sizeof(Unsigned) * CHAR_BIT)
      return FieldType(~Unsigned(0));
    else
      return FieldType((Unsigned(1) << BitWidth) - 1);
  }
}
} // end namespace flag_set_detail

/// A template designed to simplify the task of defining a wrapper type
/// for a flags bitfield.
///
/// \p Check defaults to calling \c assert but can be configured in the compiler
/// to use always-on asserts, e.g. `FlagSet<uint16_t, ASSERT_fn>`.
template <typename IntType,
          FlagSetCheck Check = &flag_set_detail::checkWithAssert>
class FlagSet {
  static_assert(std::is_integral<IntType>::value,
                "storage type for FlagSet must be an integral type");
  IntType Bits;

protected:
  template <unsigned BitWidth>
  static constexpr IntType lowMaskFor() {
    using Unsigned = std::make_unsigned_t<IntType>;
    constexpr unsigned storageBits = sizeof(IntType) * CHAR_BIT;
    static_assert(BitWidth <= storageBits, "mask wider than the storage");
    if constexpr (BitWidth == storageBits)
      return IntType(~Unsigned(0));
    else
      return IntType((Unsigned(1) << BitWidth) - 1);
  }

  template <unsigned FirstBit, unsigned BitWidth = 1>
  static constexpr IntType maskFor() {
    return lowMaskFor<BitWidth>() << FirstBit;
  }

  constexpr FlagSet(IntType bits = 0) : Bits(bits) {}

  /// Declare type checked FlagSet fields as structs deriving from this
  /// template. Describes a field of \p BitWidth bits starting at \p FirstBit,
  /// holding values of \p FieldType up to \p MaxValue.
  ///
  /// Will attempt to compute \p MaxValue automatically, but \p MaxValue is
  /// required for enums.
  ///
  /// Using this template creates a type that aggregates all the properties of a
  /// FlagSet field, which other templates can handle generically, and provides
  /// additional safety compared to FLAGSET_DEFINE_FIELD_ACCESSORS:
  /// - static checks that the field fits its storage and its maximum value fits
  ///   its bit width
  /// - runtime checks that values are within expected range, instead of just
  ///   fitting within the provided bits
  template <unsigned FirstBit, unsigned BitWidth, typename FieldType = bool,
            FieldType MaxValue =
                flag_set_detail::defaultMaxValue<FieldType, BitWidth>()>
  struct Field {
    using Type = FieldType;
    static constexpr unsigned firstBit = FirstBit;
    static constexpr unsigned bitWidth = BitWidth;
    static constexpr FieldType maxValue = MaxValue;

    static_assert(BitWidth > 0, "zero width field");
    static_assert(FirstBit + BitWidth <= sizeof(IntType) * CHAR_BIT,
                  "field larger than storage");
    static_assert(!std::is_enum<FieldType>::value || MaxValue != FieldType(0),
                  "enum fields need an explicit MaxValue");
    static_assert(IntType(MaxValue) <= lowMaskFor<BitWidth>(),
                  "MaxValue cannot be represented in BitWidth");
  };

  /// Read a single-bit flag.
  template <unsigned Bit>
  constexpr bool getFlag() const {
    return Bits & maskFor<Bit>();
  }

  /// Set a single-bit flag.
  template <unsigned Bit>
  constexpr void setFlag(bool value) {
    if (value) {
      Bits |= maskFor<Bit>();
    } else {
      Bits &= ~maskFor<Bit>();
    }
  }

  /// Read a multi-bit field.
  template <unsigned FirstBit, unsigned BitWidth, typename FieldType = IntType>
  constexpr FieldType getField() const {
    return FieldType((Bits >> FirstBit) & lowMaskFor<BitWidth>());
  }

  /// Assign to a multi-bit field.
  template <unsigned FirstBit, unsigned BitWidth, typename FieldType = IntType>
  constexpr void
  setField(typename std::enable_if<true, FieldType>::type value) {
    // Note that we suppress template argument deduction for FieldType.
    Check(IntType(value) <= lowMaskFor<BitWidth>(), "value out of range");
    assignField<FirstBit, BitWidth>(IntType(value));
  }

  /// Read the field described by \p F.
  template <typename F>
  constexpr typename F::Type getField() const {
    return getField<F::firstBit, F::bitWidth, typename F::Type>();
  }

  /// Assign to the field described by \p F.
  template <typename F>
  constexpr void setField(typename F::Type value) {
    Check(IntType(value) <= IntType(F::maxValue), "value out of range");
    assignField<F::firstBit, F::bitWidth>(IntType(value));
  }

private:
  template <unsigned FirstBit, unsigned BitWidth>
  constexpr void assignField(IntType value) {
    Bits = (Bits & ~maskFor<FirstBit, BitWidth>()) | (value << FirstBit);
  }

protected:
  // A convenient macro for defining a getter and setter for a flag.
  // Intended to be used in the body of a subclass of FlagSet.
#define FLAGSET_DEFINE_FLAG_ACCESSORS(BIT, GETTER, SETTER) \
  bool GETTER() const {                                    \
    return this->template getFlag<BIT>();                  \
  }                                                        \
  void SETTER(bool value) {                                \
    this->template setFlag<BIT>(value);                    \
  }

  // A convenient macro for defining a getter, setter and builder for a flag.
  // The builder method returns a copy of the flagset with the relevant bit set
  // to the specified value. Builder method chaining provides a clean, safe way
  // to construct flag sets within (constant) expression contexts.
#define FLAGSET_DEFINE_FLAG_ACCESSORS_AND_BUILDER(BIT, GETTER, SETTER,         \
                                                  BUILDER)                     \
  FLAGSET_DEFINE_FLAG_ACCESSORS(BIT, GETTER, SETTER)                           \
  [[nodiscard]] constexpr auto BUILDER(bool value = true) const {              \
    auto result = *this;                                                       \
    result.template setFlag<BIT>(value);                                       \
    return result;                                                             \
  }

  // A convenient macro for defining a getter and setter for a field.
  // Intended to be used in the body of a subclass of FlagSet.
#define FLAGSET_DEFINE_FIELD_ACCESSORS(BIT, WIDTH, TYPE, GETTER, SETTER) \
  constexpr TYPE GETTER() const {                                        \
    return this->template getField<BIT, WIDTH, TYPE>();                  \
  }                                                                      \
  void SETTER(TYPE value) {                                              \
    this->template setField<BIT, WIDTH, TYPE>(value);                    \
  }

  // A convenient macro to expose equality operators.
  // These can't be provided directly by FlagSet because that would allow
  // different flag sets to be compared if they happen to have the same
  // underlying type.
#define FLAGSET_DEFINE_EQUALITY(TYPENAME)                                \
  friend bool operator==(TYPENAME lhs, TYPENAME rhs) {                   \
    return lhs.getOpaqueValue() == rhs.getOpaqueValue();                 \
  }                                                                      \
  friend bool operator!=(TYPENAME lhs, TYPENAME rhs) {                   \
    return lhs.getOpaqueValue() != rhs.getOpaqueValue();                 \
  }

public:
  /// Get the bits as an opaque integer value.
  IntType getOpaqueValue() const {
    return Bits;
  }
};

} // end namespace swift

#endif
