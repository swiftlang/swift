//===--- UnicodeTest.cpp --------------------------------------------------===//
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

#include "swift/Basic/Unicode.h"
#include "gtest/gtest.h"

using namespace swift::unicode;

TEST(ExtractExtendedGraphemeCluster, Test1) {
  EXPECT_EQ("", extractFirstExtendedGraphemeCluster(""));
  EXPECT_EQ("a", extractFirstExtendedGraphemeCluster("a"));
  EXPECT_EQ("a", extractFirstExtendedGraphemeCluster("abc"));
}

TEST(IsSingleExtendedGraphemeCluster, Test1) {
  EXPECT_EQ(false, isSingleExtendedGraphemeCluster(""));
  EXPECT_EQ(true, isSingleExtendedGraphemeCluster("a"));
  EXPECT_EQ(false, isSingleExtendedGraphemeCluster("abc"));
}

TEST(IsKnownNFC, Strings) {
  // ASCII, including the empty string.
  EXPECT_TRUE(isKnownNFC(""));
  EXPECT_TRUE(isKnownNFC("hello, world"));

  // Non-ASCII scalars that are all NFC starters.
  EXPECT_TRUE(isKnownNFC("caf\xC3\xA9"));                   // U+00E9
  EXPECT_TRUE(isKnownNFC("\xE6\x97\xA5\xE6\x9C\xAC\xE8\xAA\x9E")); // CJK
  EXPECT_TRUE(isKnownNFC("\xED\x95\x9C\xEA\xB5\xAD"));      // precomposed Hangul
  EXPECT_TRUE(isKnownNFC("\xF0\x9F\x98\x80"));              // U+1F600

  // Non-starters that never compose: Hebrew points, an Arabic harakat, and a
  // Thai tone mark. Marks with different combining classes must be ordered.
  EXPECT_TRUE(isKnownNFC("\xD7\x91\xD6\xB0"));             // bet, sheva
  EXPECT_TRUE(isKnownNFC("\xD7\x91\xD6\xB0\xD6\xB4"));     // ccc 10, then 14
  EXPECT_TRUE(isKnownNFC("\xD8\xA8\xD9\x8E"));             // beh, fatha
  EXPECT_TRUE(isKnownNFC("\xE0\xB8\x81\xE0\xB9\x88"));     // ko kai, mai ek
  EXPECT_FALSE(isKnownNFC("\xD7\x91\xD6\xB4\xD6\xB0"));    // ccc 14, then 10

  // Not in NFC: base + combining acute, U+212B ANGSTROM SIGN (a singleton
  // decomposition), and decomposed Hangul jamo.
  EXPECT_FALSE(isKnownNFC("e\xCC\x81"));
  EXPECT_FALSE(isKnownNFC("\xE2\x84\xAB"));
  EXPECT_FALSE(isKnownNFC("\xE1\x84\x92\xE1\x85\xA1\xE1\x86\xAB"));

  // Conservative: these are in NFC, but a combining acute accent has an
  // NFC_QC value of "Maybe" (it can compose with a preceding scalar), and the
  // quick check can't say yes to a "maybe".
  EXPECT_FALSE(isKnownNFC("\xCC\x81"));      // a lone U+0301
  EXPECT_FALSE(isKnownNFC("q\xCC\x81"));     // q has no precomposed form

  // Ill-formed UTF-8 is never NFC.
  EXPECT_FALSE(isKnownNFC("\xC3"));
  EXPECT_FALSE(isKnownNFC("a\xFF"));
  EXPECT_FALSE(isKnownNFC("\xED\xA0\x80")); // an encoded surrogate
  EXPECT_FALSE(isKnownNFC("\xC0\x80"));         // overlong NUL
  EXPECT_FALSE(isKnownNFC("\xF4\x90\x80\x80")); // above U+10FFFF
  EXPECT_FALSE(isKnownNFC("\xE6\x97"));         // truncated 3-byte sequence
  EXPECT_FALSE(isKnownNFC("caf\xC3"));          // truncated at the end
}

TEST(IsAssignedScalar, SpotChecks) {
  // Assigned: ASCII, Latin-1, CJK, Hangul syllables, emoji, a combining mark.
  for (uint32_t c : {0x0u, 0x41u, 0x7Fu, 0xE9u, 0x301u, 0x65E5u, 0xAC00u,
                     0xD7A3u, 0x1F600u, 0xE0001u})
    EXPECT_TRUE(isAssignedScalar(c)) << std::hex << c;

  // Private use code points and surrogates have categories that never change.
  EXPECT_TRUE(isAssignedScalar(0xE000));
  EXPECT_TRUE(isAssignedScalar(0xF0000));
  EXPECT_TRUE(isAssignedScalar(0xD800));

  // Unassigned: reserved code points, and noncharacters.
  for (uint32_t c : {0x378u, 0x379u, 0x2FE0u, 0xFDD0u, 0xFDEFu, 0xFFFEu,
                     0xFFFFu, 0x1FFFFu, 0x40000u, 0xE0080u, 0x10FFFFu})
    EXPECT_FALSE(isAssignedScalar(c)) << std::hex << c;

  // Out of range.
  EXPECT_FALSE(isAssignedScalar(0x110000));
  EXPECT_FALSE(isAssignedScalar(0xFFFFFFFF));
}

TEST(IsAssignedScalar, FullRange) {
  unsigned assigned = 0;
  bool inPlane4Through13 = false;
  for (uint32_t c = 0; c <= 0x10FFFF; ++c) {
    if (!isAssignedScalar(c))
      continue;
    ++assigned;
    if (c >= 0x40000 && c <= 0xDFFFF)
      inPlane4Through13 = true;
  }
  // Unicode has well over 150,000 assigned code points (counting private use
  // and surrogates, almost 300,000), and nothing in planes 4 through 13.
  EXPECT_GT(assigned, 150000u);
  EXPECT_LT(assigned, 0x110000u);
  EXPECT_FALSE(inPlane4Through13);
}

TEST(IsKnownNFC, UnassignedScalars) {
  // These are all "starters" as far as the starter table can tell, but they
  // aren't assigned, so they can't be known to be NFC.
  EXPECT_FALSE(isKnownNFC("\xCD\xB8"));         // U+0378
  EXPECT_FALSE(isKnownNFC("abc\xEF\xBF\xBF"));  // U+FFFF, a noncharacter
  EXPECT_FALSE(isKnownNFC("\xF1\x80\x80\x80")); // U+40000
  EXPECT_FALSE(isKnownNFC("\xF4\x8F\xBF\xBF")); // U+10FFFF

  // Private use code points are assigned, and starters.
  EXPECT_TRUE(isKnownNFC("\xEE\x80\x80"));      // U+E000
}
