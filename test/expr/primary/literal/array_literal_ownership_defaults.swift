// RUN: %target-typecheck-verify-swift
// RUN: %target-typecheck-verify-swift -enable-experimental-feature CollectionLiteralsWithOwnership

// REQUIRES: swift_feature_CollectionLiteralsWithOwnership

// Array literals without a contextual type default to Array, whether or not
// the ownership-aware array literal protocols are in use.

func untyped() {
  let strings = ["a", "b"]
  let _: [String] = strings
  let ints = [1, 2, 3]
  let _: [Int] = ints
  let mixed = [1, 2.5]
  let _: [Double] = mixed
  let nested = [[1], [2, 3]]
  let _: [[Int]] = nested
}

func emptyArgument(_ a: inout [Int]) {
  a.replaceSubrange(0..<0, with: [])
}

