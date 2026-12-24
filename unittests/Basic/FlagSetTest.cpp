//===--- FlagSetTest.cpp --------------------------------------------------===//
//
// This source file is part of the Swift.org open source project
//
// Copyright (c) 2014 - 2026 Apple Inc. and the Swift project authors
// Licensed under Apache License v2.0 with Runtime Library Exception
//
// See https://swift.org/LICENSE.txt for license information
// See https://swift.org/CONTRIBUTORS.txt for the list of Swift project authors
//
//===----------------------------------------------------------------------===//

#include "swift/Basic/FlagSet.h"
#include "swift/Basic/Assertions.h"
#include "gtest/gtest.h"

using namespace swift;

namespace {

enum class Color : uint8_t { Red, Green, Blue, Last = Blue };

class TestFlags : public FlagSet<uint16_t, ASSERT_fn> {
public:
  struct Flag : Field<0, 1> {};
  struct Count : Field<1, 3, unsigned> {};
  struct Hue : Field<4, 2, Color, Color::Last> {};
  struct High : Field<13, 3, unsigned> {};

  explicit constexpr TestFlags(uint16_t bits = 0) : FlagSet(bits) {}

  using FlagSet::getField;
  using FlagSet::setField;
};

class WideFlags : public FlagSet<uint32_t> {
public:
  struct All : Field<0, 32, uint32_t> {};

  using FlagSet::getField;
  using FlagSet::setField;
};

class WidestFlags : public FlagSet<uint64_t> {
public:
  struct All : Field<0, 64, uint64_t> {};

  using FlagSet::getField;
  using FlagSet::setField;
};

} // end anonymous namespace

TEST(FlagSet, FieldRoundTrip) {
  TestFlags flags;
  flags.setField<TestFlags::Flag>(true);
  flags.setField<TestFlags::Count>(5);
  flags.setField<TestFlags::Hue>(Color::Blue);

  EXPECT_EQ(flags.getOpaqueValue(), 0b10'101'1);
  EXPECT_TRUE(flags.getField<TestFlags::Flag>());
  EXPECT_EQ(flags.getField<TestFlags::Count>(), 5u);
  EXPECT_EQ(flags.getField<TestFlags::Hue>(), Color::Blue);
}

TEST(FlagSet, SetFieldPreservesOtherBits) {
  TestFlags flags(0xFFFF);
  flags.setField<TestFlags::Count>(0);
  EXPECT_EQ(flags.getOpaqueValue(), 0xFFF1);

  flags.setField<TestFlags::Flag>(false);
  EXPECT_EQ(flags.getOpaqueValue(), 0xFFF0);
}

TEST(FlagSet, DescriptorAndOffsetAccessorsAgree) {
  TestFlags flags;
  flags.setField<TestFlags::Count>(6);
  EXPECT_EQ((flags.getField<1, 3, unsigned>()), 6u);

  flags.setField<1, 3, unsigned>(3);
  EXPECT_EQ(flags.getField<TestFlags::Count>(), 3u);
}

TEST(FlagSet, MaximumValuesFit) {
  TestFlags flags;
  flags.setField<TestFlags::Count>(7);
  flags.setField<TestFlags::Hue>(Color::Last);
  EXPECT_EQ(flags.getField<TestFlags::Count>(), 7u);
  EXPECT_EQ(flags.getField<TestFlags::Hue>(), Color::Last);
}

TEST(FlagSet, FieldAtTopOfStorage) {
  TestFlags flags;
  flags.setField<TestFlags::High>(5);
  EXPECT_EQ(flags.getOpaqueValue(), 0xA000);
  EXPECT_EQ(flags.getField<TestFlags::High>(), 5u);

  TestFlags full(0xFFFF);
  full.setField<TestFlags::High>(0);
  EXPECT_EQ(full.getOpaqueValue(), 0x1FFF);
}

TEST(FlagSet, FieldSpanningAllOfStorage) {
  WideFlags wide;
  wide.setField<WideFlags::All>(0xFFFF'FFFF);
  EXPECT_EQ(wide.getOpaqueValue(), 0xFFFF'FFFFu);
  wide.setField<WideFlags::All>(0);
  EXPECT_EQ(wide.getOpaqueValue(), 0u);

  WidestFlags widest;
  widest.setField<WidestFlags::All>(~uint64_t(0));
  EXPECT_EQ(widest.getField<WidestFlags::All>(), ~uint64_t(0));
}

TEST(FlagSet, UsableInConstantExpressions) {
  constexpr TestFlags flags = [] {
    TestFlags flags;
    flags.setField<TestFlags::Count>(5);
    flags.setField<TestFlags::Hue>(Color::Green);
    return flags;
  }();
  static_assert(flags.getField<TestFlags::Count>() == 5);
  static_assert(flags.getField<TestFlags::Hue>() == Color::Green);
}

TEST(FlagSetDeathTest, ValueWiderThanField) {
  TestFlags flags;
  EXPECT_DEATH(flags.setField<TestFlags::Count>(8), "value out of range");
}

TEST(FlagSetDeathTest, ValueAboveMaxValue) {
  // Fits in the field's two bits, but exceeds Color::Last.
  TestFlags flags;
  EXPECT_DEATH(flags.setField<TestFlags::Hue>(Color(3)), "value out of range");
}

TEST(FlagSetDeathTest, OffsetAccessorValueWiderThanField) {
  TestFlags flags;
  EXPECT_DEATH((flags.setField<1, 3, unsigned>(8)), "value out of range");
}
