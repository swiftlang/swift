//===--- ArrayHashing.swift -----------------------------------------------===//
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

// Hashing arrays of bytes, e.g. digests or binary keys in a `Set` or as
// `Dictionary` keys. `Array<Int>` is a control: it's not affected by the
// byte-array fast path in `hash(into:)`.

import TestsUtils

public let benchmarks = [
  BenchmarkInfo(
    name: "Array.hash.UInt8.16",
    runFunction: { run_hash(bytes16, iterations: 1_000 * $0) },
    tags: [.validation, .api, .Array],
    setUpFunction: { blackHole(bytes16) }),
  BenchmarkInfo(
    name: "Array.hash.UInt8.65",
    runFunction: { run_hash(bytes65, iterations: 1_000 * $0) },
    tags: [.validation, .api, .Array],
    setUpFunction: { blackHole(bytes65) }),
  BenchmarkInfo(
    name: "Array.hash.UInt8.1024",
    runFunction: { run_hash(bytes1024, iterations: 100 * $0) },
    tags: [.validation, .api, .Array],
    setUpFunction: { blackHole(bytes1024) }),
  BenchmarkInfo(
    name: "Array.hash.Int8.65",
    runFunction: { run_hash(signed65, iterations: 1_000 * $0) },
    tags: [.validation, .api, .Array],
    setUpFunction: { blackHole(signed65) }),
  BenchmarkInfo(
    name: "Array.hash.Int.65",
    runFunction: { run_hash(ints65, iterations: 1_000 * $0) },
    tags: [.validation, .api, .Array],
    setUpFunction: { blackHole(ints65) }),
  BenchmarkInfo(
    name: "Array.hashValue.UInt8.65",
    runFunction: { run_hashValue(bytes65, iterations: 1_000 * $0) },
    tags: [.validation, .api, .Array],
    setUpFunction: { blackHole(bytes65) }),
  BenchmarkInfo(
    name: "Set.contains.Array.UInt8.65",
    runFunction: run_setContains,
    tags: [.validation, .api, .Set, .Array],
    setUpFunction: { blackHole(byteArraySet) }),
]

func makeBytes(count: Int, seed: UInt32) -> [UInt8] {
  var state = seed
  return (0 ..< count).map { _ in
    state = state &* 1_664_525 &+ 1_013_904_223
    return UInt8(truncatingIfNeeded: state >> 24)
  }
}

let bytes16 = makeBytes(count: 16, seed: 1)
let bytes65 = makeBytes(count: 65, seed: 2)
let bytes1024 = makeBytes(count: 1024, seed: 3)
let signed65 = bytes65.map { Int8(bitPattern: $0) }
let ints65 = bytes65.map { Int($0) }
let byteArrays65 = (0 ..< 1_000).map {
  makeBytes(count: 65, seed: UInt32($0) &+ 100)
}
let byteArraySet = Set(byteArrays65)

@inline(never)
func run_hash<Element: Hashable>(_ array: [Element], iterations: Int) {
  let array = identity(array)
  var sink = 0
  for _ in 0 ..< iterations {
    var hasher = Hasher()
    hasher.combine(array)
    sink &+= hasher.finalize()
  }
  blackHole(sink)
}

@inline(never)
func run_hashValue(_ array: [UInt8], iterations: Int) {
  let array = identity(array)
  var sink = 0
  for _ in 0 ..< iterations {
    sink &+= array.hashValue
  }
  blackHole(sink)
}

@inline(never)
func run_setContains(_ n: Int) {
  let set = identity(byteArraySet)
  let probes = identity(byteArrays65)
  var hits = 0
  for _ in 0 ..< n {
    for probe in probes where set.contains(probe) {
      hits &+= 1
    }
  }
  check(hits == n * probes.count)
}
