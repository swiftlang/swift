// RUN: %target-swift-frontend -emit-ir -O -module-name repro %s | %FileCheck %s
// RUN: %target-swift-frontend -emit-ir -Onone -module-name repro %s | %FileCheck %s --check-prefix=ONONE

// REQUIRES: CPU=arm64 || CPU=arm64e || CPU=aarch64

// rdar://186339599
//
// The native calling convention may produce components that overlap: an
// integer unit can cover the bytes of a neighboring 'half'. Overlapping
// non-integer components must go to the second ("overlapped") coercion
// struct regardless of whether they come before or after the integer unit.
// This used to work only when the 'half' came first and crashed IRGen (or
// silently dropped fields in no-asserts compilers) otherwise.
//
// The signatures below are the shipping ABI and must not change.

// The reproducer from the radar: 'c' and 'd' (bytes 10..13) are lowered to an
// i64 at offset 8, which overlaps 'b'.
struct P {
  var a: UInt64
  var b: Float16
  var c: UInt16
  var d: UInt8
}

public func use() {
  _ = P(a: 0, b: 0, c: 0, d: 0)
}

// ONONE-LABEL: define hidden swiftcc i64 @"$s5repro1PV1as6UInt64Vvg"(i64 %0, half %1, i64 %2)
// ONONE-NOT: x i8], i64 }
// ONONE: ret i64

public struct PublicP {
  public var a: UInt64
  public var b: Float16
  public var c: UInt16
  public var d: UInt8
}

// CHECK-LABEL: define {{.*}}swiftcc { i64, half, i64 } @"$s5repro5passPyAA7PublicPVADF"(i64 %0, half %1, i64 %2)
@inline(never)
public func passP(_ p: PublicP) -> PublicP { p }

// The integer unit (bytes 0..8) overlaps the following 'c' at offset 6.
public struct PublicS {
  public var a: Int32
  public var b: Int16
  public var c: Float16
}

// CHECK-LABEL: define {{.*}}swiftcc { i64, half } @"$s5repro5passSyAA7PublicSVADF"(i64 %0, half %1)
@inline(never)
public func passS(_ s: PublicS) -> PublicS { s }

public struct PublicR {
  public var a: UInt8
  public var b: UInt64
  public var c: UInt32
  public var d: UInt8
  public var e: Float16
}

// CHECK-LABEL: define {{.*}}swiftcc { i8, i64, i64, half } @"$s5repro5passRyAA7PublicRVADF"(i8 %0, i64 %1, i64 %2, half %3)
@inline(never)
public func passR(_ r: PublicR) -> PublicR { r }

// Overlaps on both sides of the 'half' pair.
public struct PublicT {
  public var a: UInt32
  public var b: UInt8
  public var c: Float16
  public var d: Float16
  public var e: UInt8
  public var f: UInt16
}

// CHECK-LABEL: define {{.*}}swiftcc { i64, half, half, i64 } @"$s5repro5passTyAA7PublicTVADF"(i64 %0, half %1, half %2, i64 %3)
@inline(never)
public func passT(_ t: PublicT) -> PublicT { t }
