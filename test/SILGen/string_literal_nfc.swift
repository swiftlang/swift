// RUN: %target-swift-emit-silgen -Xllvm -sil-print-types %s | %FileCheck %s

// String literals tell the standard library whether they're ASCII and whether
// they're known to be in NFC: `isASCII` then `isNFC`.

// CHECK-LABEL: sil hidden [ossa] @$s18string_literal_nfc5asciiSSyF
// CHECK:         string_literal utf8 "plain ascii text"
// CHECK:         [[ASCII:%.*]] = integer_literal $Builtin.Int1, -1
// CHECK-NEXT:    [[NFC:%.*]] = integer_literal $Builtin.Int1, -1
// CHECK:         apply {{%.*}}({{%.*}}, {{%.*}}, [[ASCII]], [[NFC]], {{%.*}})
func ascii() -> String { "plain ascii text" }

// Precomposed, so NFC but not ASCII.
// CHECK-LABEL: sil hidden [ossa] @$s18string_literal_nfc11precomposedSSyF
// CHECK:         string_literal utf8 "café"
// CHECK:         [[ASCII:%.*]] = integer_literal $Builtin.Int1, 0
// CHECK-NEXT:    [[NFC:%.*]] = integer_literal $Builtin.Int1, -1
// CHECK:         apply {{%.*}}({{%.*}}, {{%.*}}, [[ASCII]], [[NFC]], {{%.*}})
func precomposed() -> String { "caf\u{E9}" }

// CHECK-LABEL: sil hidden [ossa] @$s18string_literal_nfc3cjkSSyF
// CHECK:         string_literal utf8 "日本語"
// CHECK:         integer_literal $Builtin.Int1, 0
// CHECK-NEXT:    integer_literal $Builtin.Int1, -1
func cjk() -> String { "日本語" }

// CHECK-LABEL: sil hidden [ossa] @$s18string_literal_nfc6hangulSSyF
// CHECK:         integer_literal $Builtin.Int1, 0
// CHECK-NEXT:    integer_literal $Builtin.Int1, -1
func hangul() -> String { "\u{D55C}\u{AD6D}\u{C5B4}" }

// Decomposed: "e" followed by a combining acute accent.
// CHECK-LABEL: sil hidden [ossa] @$s18string_literal_nfc10decomposedSSyF
// CHECK:         integer_literal $Builtin.Int1, 0
// CHECK-NEXT:    integer_literal $Builtin.Int1, 0
func decomposed() -> String { "cafe\u{301}" }

// U+212B ANGSTROM SIGN has a singleton canonical decomposition, so it isn't NFC.
// CHECK-LABEL: sil hidden [ossa] @$s18string_literal_nfc8angstromSSyF
// CHECK:         integer_literal $Builtin.Int1, 0
// CHECK-NEXT:    integer_literal $Builtin.Int1, 0
func angstrom() -> String { "\u{212B}" }

// Non-starters that can't compose with anything, like a Hebrew point, are
// fine as long as they're in canonical order.
// CHECK-LABEL: sil hidden [ossa] @$s18string_literal_nfc6hebrewSSyF
// CHECK:         integer_literal $Builtin.Int1, 0
// CHECK-NEXT:    integer_literal $Builtin.Int1, -1
func hebrew() -> String { "\u{5D1}\u{5B0}\u{5B4}" }

// Marks out of canonical order aren't NFC.
// CHECK-LABEL: sil hidden [ossa] @$s18string_literal_nfc9reorderedSSyF
// CHECK:         integer_literal $Builtin.Int1, 0
// CHECK-NEXT:    integer_literal $Builtin.Int1, 0
func reordered() -> String { "\u{5D1}\u{5B4}\u{5B0}" }

// Conservative: NFC, but a combining acute accent has an NFC_QC value of
// "Maybe" (it can compose with a preceding scalar), so we don't claim it.
// CHECK-LABEL: sil hidden [ossa] @$s18string_literal_nfc12loneCombinerSSyF
// CHECK:         integer_literal $Builtin.Int1, 0
// CHECK-NEXT:    integer_literal $Builtin.Int1, 0
func loneCombiner() -> String { "\u{301}" }

// Unassigned scalars (U+0378 here, and the noncharacter U+FFFF) look like
// starters to the starter table, but can't be known to be NFC: a future version
// of Unicode could assign them as combining marks.
// CHECK-LABEL: sil hidden [ossa] @$s18string_literal_nfc10unassignedSSyF
// CHECK:         integer_literal $Builtin.Int1, 0
// CHECK-NEXT:    integer_literal $Builtin.Int1, 0
func unassigned() -> String { "\u{378}" }

// CHECK-LABEL: sil hidden [ossa] @$s18string_literal_nfc12noncharacterSSyF
// CHECK:         integer_literal $Builtin.Int1, 0
// CHECK-NEXT:    integer_literal $Builtin.Int1, 0
func noncharacter() -> String { "caf\u{E9}\u{FFFF}" }

// Private use scalars are assigned and starters, so they're fine.
// CHECK-LABEL: sil hidden [ossa] @$s18string_literal_nfc10privateUseSSyF
// CHECK:         integer_literal $Builtin.Int1, 0
// CHECK-NEXT:    integer_literal $Builtin.Int1, -1
func privateUse() -> String { "\u{E000}" }

// A type that doesn't implement `isNFC` itself, like StaticString, gets the
// protocol's default for it, which ignores the flag and is transparent.
// CHECK-LABEL: sil hidden [ossa] @$s18string_literal_nfc12staticString
// CHECK:         [[INIT:%.*]] = function_ref @$ss34_ExpressibleByBuiltinStringLiteralPsE{{.*}}NFC{{.*}} : $@convention(method) <{{.*}}> (Builtin.RawPointer, Builtin.Word, Builtin.Int1, Builtin.Int1, @thick {{.*}}) -> @out
// CHECK:         apply [[INIT]]<StaticString>(
func staticString() -> StaticString { "caf\u{E9}" }

// In generic code the conformance is abstract, so the literal is a call through
// the witness table. The `isNFC` requirement isn't in the witness tables of an
// older standard library, so the original requirement has to be used there.
// CHECK-LABEL: sil hidden [ossa] @$s18string_literal_nfc7generic
// CHECK:         witness_method $T.StringLiteralType, #_ExpressibleByBuiltinStringLiteral.init!allocator : {{.*}} (Builtin.RawPointer, Builtin.Word, Builtin.Int1) -> Self
func generic<T: ExpressibleByStringLiteral>(_: T.Type) -> T { "caf\u{E9}" }
