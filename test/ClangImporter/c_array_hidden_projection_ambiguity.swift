// The projection of a C array that isn't visible in the current mode must not
// compete with the visible one in overload resolution, even when access
// control would otherwise let it through.

// RUN: %target-typecheck-verify-swift %clang-importer-sdk -disable-access-control -target %target-has-inline-array-triple
// RUN: %target-typecheck-verify-swift %clang-importer-sdk -D TESTABLE -target %target-has-inline-array-triple
// RUN: %target-typecheck-verify-swift %clang-importer-sdk -disable-access-control -D MODERN -enable-experimental-feature ModernImportedCArraysOnly -target %target-has-inline-array-triple
// RUN: %target-typecheck-verify-swift %clang-importer-sdk -D TESTABLE -D MODERN -enable-experimental-feature ModernImportedCArraysOnly -target %target-has-inline-array-triple

// REQUIRES: swift_feature_ModernImportedCArraysOnly

// expected-warning@<unknown> * {{libc not found for }}

#if TESTABLE
@testable import ctypes
#else
import ctypes
#endif

func use<T>(_: T) {}
func useInout<T>(_: inout T) {}

func generic(_ s: inout StructWithPlainAndArrayFields) {
  withUnsafeMutableBytes(of: &s.small) { _ in }
  withUnsafeBytes(of: s.small) { _ in }
  use(s.small)
  useInout(&s.small)

  use(smallGlobalArray)
  useInout(&smallGlobalArray)
}

// Too large for a tuple, so the counterpart is hidden storage.
func hugeArray(_ s: inout StructWithSmallAndHugeArrayFields) {
  withUnsafeMutableBytes(of: &s.huge) { _ in }
  use(s.huge)
  useInout(&s.huge)
}

func visibleProjectionWins(_ s: StructWithPlainAndArrayFields) {
#if MODERN
  let _: [4 of Int32] = s.small
  let _: [4 of Int32] = smallGlobalArray
#else
  let _: (Int32, Int32, Int32, Int32) = s.small
  let _: (Int32, Int32, Int32, Int32) = smallGlobalArray
#endif
}
