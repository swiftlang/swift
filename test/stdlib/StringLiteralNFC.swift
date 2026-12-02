// RUN: %target-run-simple-swift
// RUN: %target-run-simple-swift(-O)
// REQUIRES: executable_test
// REQUIRES: PTRSIZE=64

// Non-ASCII string literals that the compiler can prove are in NFC are
// created with the isNFC flag set. Make sure the flag is set when it should
// be, and that strings with the flag behave the same as equal strings without.

import StdlibUnittest

let tests = TestSuite("StringLiteralNFC")

// Bit 62 of the first word (the count-and-flags word) is isNFC, and bit 63 is
// isASCII, for large strings.
func rawFlags(_ s: String) -> (isASCII: Bool, isNFC: Bool) {
  let bits = unsafeBitCast(s, to: (UInt64, UInt64).self).0
  return (bits & (1 << 63) != 0, bits & (1 << 62) != 0)
}

// Makes a copy that definitely wasn't created from a literal.
@inline(never)
func dynamic(_ s: String) -> String {
  String(decoding: Array(s.utf8), as: UTF8.self)
}

// These are all more than 15 UTF-8 code units long, so they're large strings.
// They're in NFC, and not ASCII.
let nfcLiterals: [String] = [
  "café au lait, s'il vous plaît",
  "日本語のテキストをここに書きます",
  "한국어 텍스트입니다. 한국어 텍스트입니다.",
  "Привет, мир! Как ваши дела?",
  "😀😃😄😁😆😅🤣😂🙂🙃😉😊",
  "ﬁnancial résumé ﬀ ﬃ — with ligatures",
  "αβγδεζηθικλμνξοπρστυφχψω",
  "private use \u{E000}\u{F0000} characters",
  "\u{5D1}\u{5B0}\u{5D1}\u{5B0}\u{5D1}\u{5B0}\u{5D1}\u{5B0}\u{5D1}\u{5B0}\u{5D1}\u{5B0}", // Hebrew points
  "\u{E01}\u{E48}\u{E01}\u{E48}\u{E01}\u{E48}\u{E01}\u{E48}\u{E01}\u{E48}\u{E01}\u{E48}", // Thai tone marks
]

// These are not in NFC, or are in NFC but the compiler can't prove it, such as
// a combining accent that could compose with a preceding scalar. They're all
// more than 15 code units, and none should get the flag.
let nonNFCLiterals: [String] = [
  "q\u{301}uick brown fox with an uncomposable accent", // NFC, not provably
  "cafe\u{301} au lait, s'il vous plaît",   // decomposed
  "\u{212B}ngstr\u{F6}m, Angstrom sign here", // singleton decomposition
  "\u{1112}\u{1161}\u{11AB}\u{1100}\u{1173}\u{11AF} jamo",
  "\u{301}\u{301}\u{301}\u{301}\u{301}\u{301}\u{301}\u{301}", // NFC, not provably
  "\u{5D1}\u{5B4}\u{5B0}\u{5D1}\u{5B4}\u{5B0}\u{5D1}\u{5B4}\u{5B0}", // marks out of order
  "unassigned scalar \u{378} and more text", // not assigned in this Unicode
  "noncharacter \u{FFFF} and more text here", // never assigned
]

tests.test("flags") {
  for s in nfcLiterals {
    let (isASCII, isNFC) = rawFlags(s)
    expectFalse(isASCII, "\(s)")
    expectTrue(isNFC, "\(s)")
    // A copy that isn't a literal doesn't know that it's NFC.
    expectFalse(rawFlags(dynamic(s)).isNFC, "\(s)")
  }
  for s in nonNFCLiterals {
    expectFalse(rawFlags(s).isNFC, "\(s)")
  }
  let ascii = "just plain ASCII text, quite long"
  expectTrue(rawFlags(ascii).isASCII)
  expectTrue(rawFlags(ascii).isNFC)
}

tests.test("equality/hashing") {
  for s in nfcLiterals + nonNFCLiterals {
    let d = dynamic(s)
    expectEqual(s, d)
    expectEqual(s.hashValue, d.hashValue, "\(s)")
  }

  // Canonically equivalent strings are equal and hash the same, whichever one
  // has the flag.
  let composed = "café au lait, s'il vous plaît"
  let decomposed = "cafe\u{301} au lait, s'il vous plaît"
  expectTrue(rawFlags(composed).isNFC)
  expectFalse(rawFlags(decomposed).isNFC)
  expectEqual(composed, decomposed)
  expectEqual(composed.hashValue, decomposed.hashValue)
}

tests.test("mutation") {
  // Mutating a flagged literal produces correct results.
  for s in nfcLiterals {
    var m = s
    m.append("\u{301}")
    expectEqual(m, dynamic(s) + "\u{301}")
    expectEqual(m.hashValue, (dynamic(s) + "\u{301}").hashValue)
    var n = s
    n.removeLast()
    expectEqual(n, String(dynamic(s).dropLast()))
    // The isNFC flag doesn't persist beyond mutation.
    expectFalse(rawFlags(m).isNFC)
    expectFalse(rawFlags(n).isNFC)
  }
}

runAllTests()
