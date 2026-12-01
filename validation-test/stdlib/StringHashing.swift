//===--- StringHashing.swift ----------------------------------------------===//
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

// RUN: %target-run-stdlib-swift
// REQUIRES: executable_test

import Swift
import StdlibUnittest

var tests = TestSuite("StringHashing")

extension String {
  var referenceHashValue: Int {
    var hasher = Hasher(_seed: 0)
    for byte in _nfcCodeUnits {
      hasher.combine(byte)
    }
    hasher.combine(0xFF as UInt8)
    return hasher.finalize()
  }

  var scalarDescription: String {
    unicodeScalars.map { String($0.value, radix: 16) }.description
  }
}

/// Returns an array of strings with the given scalar alone and in contexts
/// that exercise the quick check algorithm.
///
/// Contexts:
/// - Combining marks after the scalar
/// - Hangul jamo around it
/// - Composition-excluded Tibetan sequences
private func contexts(for scalar: Unicode.Scalar) -> [String] {
  let s = String(scalar)
  var result = [
    s, "a" + s, s + "a", s + s, "\u{1100}" + s,
    s + "\u{11A8}", "\u{4E00}" + s + "\u{AC00}", "\u{0F42}" + s + "\u{0FB7}",
    "\u{0F43}" + s,
  ]
  for mark in [
    "\u{300}", "\u{301}", "\u{323}", "\u{338}", "\u{93C}", "\u{1161}",
    "\u{3099}", "\u{F71}",
  ] {
    result.append(s + mark)
    result.append(mark + s)
    result.append("e" + s + mark + "\u{301}")
  }
  return result
}

// Every BMP scalar, in each of those contexts.
tests.test("StringHashing/HashMatchesNFCCodeUnits") {
  for value in UInt32(0)...0xFFFF {
    guard let scalar = Unicode.Scalar(value) else { continue }
    for string in contexts(for: scalar) {
      let expected = string.referenceHashValue
      expectEqual(
        expected, string.hashValue, "String: \(string.scalarDescription)")
      expectEqual(
        expected, string[...].hashValue,
        "Substring: \(string.scalarDescription)")
    }
  }
}

// Scalars outside the BMP are in the starter table as well, in a different
// block than the BMP scalars above.
tests.test("StringHashing/HashMatchesNFCCodeUnitsAboveBMP") {
  for value in stride(from: UInt32(0x10000), through: 0x10FFFF, by: 31) {
    guard let scalar = Unicode.Scalar(value) else { continue }
    let s = String(scalar)
    for string in [s, "a" + s, s + "\u{301}", "\u{1F600}" + s] {
      expectEqual(string.referenceHashValue, string.hashValue)
    }
  }
}

// Canonically equivalent strings must be equal and hash equal. Each group is a
// set of spellings of the same text, covering the cases where a quick check
// that wrongly passed a string would give a different answer:
// composition-excluded scalars, singletons, Hangul, and combining marks that
// need reordering.
tests.test("StringHashing/CanonicalEquivalenceAndHashing") {
  let groups: [[String]] = [
    ["\u{0F43}", "\u{0F42}\u{0FB7}"],                  // composition-excluded
    ["\u{AC00}", "\u{1100}\u{1161}"],                  // Hangul LV
    ["\u{AC01}", "\u{1100}\u{1161}\u{11A8}"],          // Hangul LVT
    ["\u{00E9}", "e\u{301}"],
    ["\u{212B}", "\u{00C5}", "A\u{30A}"],              // ANGSTROM SIGN
    ["\u{212A}", "K"],                                 // KELVIN SIGN
    ["\u{037E}", ";"],                                 // GREEK QUESTION MARK
    ["\u{1E9B}\u{323}", "\u{17F}\u{323}\u{307}"],
    ["\u{0958}", "\u{0915}\u{093C}"],                  // composition-excluded
    ["a\u{323}\u{301}", "a\u{301}\u{323}", "\u{1EA1}\u{301}"],
    ["\u{304B}\u{3099}", "\u{304C}"],
    ["\u{0344}", "\u{0308}\u{0301}"],
    ["\u{4E00}", "\u{4E00}"],
    ["\u{F900}", "\u{8C48}"],                        // CJK compatibility
  ]
  for group in groups {
    for a in group {
      for b in group {
        expectEqual(a, b)
        expectEqual(a[...], b[...])
        expectEqual(a.hashValue, b.hashValue)
        expectEqual(a[...].hashValue, b[...].hashValue)
        expectEqual(a.hashValue, b[...].hashValue)
      }
    }
  }
}

// Strings that are not equal must not collapse into each other because a quick
// check or hash shortcut thought they were NFC.
tests.test("StringHashing/NonEquivalentStaysDistinct") {
  let pairs: [(String, String)] = [
    ("\u{0F43}", "\u{0F42}"),
    ("\u{AC00}", "\u{AC01}"),
    ("K", "J"),
    ("\u{00E9}", "e"),
    ("\u{3042}", "\u{3044}"),
  ]
  for (a, b) in pairs {
    expectNotEqual(a, b)
    // Not technically required, but a collision here points to an issue.
    expectNotEqual(a.hashValue, b.hashValue)
  }
}

runAllTests()
