// RUN: %target-run-simple-swift
// REQUIRES: executable_test
// UNSUPPORTED: use_os_stdlib, back_deployment_runtime

import StdlibUnittest

#if canImport(fenv_h)
import fenv_h
#elseif canImport(Darwin.C.fenv)
import Darwin.C.fenv
#elseif canImport(Glibc)
import Glibc
#elseif canImport(Musl)
import Musl
#elseif canImport(Android)
import Android
#elseif canImport(CRT)
import CRT
#endif

let tests = TestSuite("FloatingPointRoundingFenv")

#if (arch(arm64) || arch(arm64_32) || (os(macOS) && arch(x86_64))) && (canImport(fenv_h) || canImport(Darwin.C.fenv) || canImport(Glibc) || canImport(Musl) || canImport(Android) || canImport(CRT))

@inline(never)
func withRoundingMode<T>(_ mode: CInt, _ body: () -> T) -> T {
  let set = fesetround(mode)
  let result = _opaqueIdentity(body())
  let reset = fesetround(CInt(FE_TONEAREST))
  expectEqual(0, set)
  expectEqual(0, reset)
  return result
}

@inline(never)
func genericRounded<T: FloatingPoint>(_ x: T) -> T {
  x.rounded(.toNearestOrEven)
}

func check<T: BinaryFloatingPoint, Bits: Equatable>(
  _ type: T.Type,
  bits: (T) -> Bits,
  rounded: (T) -> T,
  round: (inout T) -> Void
) {
  let finite: [(Double, Double)] = [
    (-2.5, -2.0), (-1.5, -2.0), (-1.25, -1.0), (-0.5, -0.0), (-0.25, -0.0),
    (-0.0, -0.0), (0.0, 0.0), (0.25, 0.0), (0.5, 0.0), (1.25, 1.0), (1.5, 2.0), (2.5, 2.0),
  ]
  let cases: [(T, T)] = [(-T.infinity, -T.infinity), (-T.greatestFiniteMagnitude, -T.greatestFiniteMagnitude)]
    + finite.map { (T($0.0), T($0.1)) }
    + [(T.greatestFiniteMagnitude, T.greatestFiniteMagnitude), (T.infinity, T.infinity)]

  for mode in [CInt(FE_TONEAREST), CInt(FE_DOWNWARD), CInt(FE_UPWARD), CInt(FE_TOWARDZERO)] {
    for (input, expected) in cases {
      expectEqual(bits(expected), bits(withRoundingMode(mode) { rounded(_opaqueIdentity(input)) }))
      expectEqual(bits(expected), bits(withRoundingMode(mode) { var x = _opaqueIdentity(input); round(&x); return x }))
      expectEqual(bits(expected), bits(withRoundingMode(mode) { genericRounded(_opaqueIdentity(input)) }))
    }
    expectTrue(withRoundingMode(mode) { rounded(_opaqueIdentity(T.nan)) }.isNaN)
    expectTrue(withRoundingMode(mode) { genericRounded(_opaqueIdentity(T.nan)) }.isNaN)
  }
}

tests.test("Double") {
  check(Double.self, bits: \.bitPattern, rounded: { $0.rounded(.toNearestOrEven) }, round: { $0.round(.toNearestOrEven) })
}

tests.test("Float") {
  check(Float.self, bits: \.bitPattern, rounded: { $0.rounded(.toNearestOrEven) }, round: { $0.round(.toNearestOrEven) })
}

#if !((os(macOS) || targetEnvironment(macCatalyst)) && arch(x86_64))
if #available(macOS 11.0, iOS 14.0, watchOS 7.0, tvOS 14.0, *) {
  tests.test("Float16") {
    check(Float16.self, bits: \.bitPattern, rounded: { $0.rounded(.toNearestOrEven) }, round: { $0.round(.toNearestOrEven) })
  }
}
#endif

#endif

runAllTests()
