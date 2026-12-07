// RUN: %target-run-simple-swift(-Onone)
// RUN: %target-run-simple-swift(-O)
// REQUIRES: executable_test

import StdlibUnittest

// `Array`, `ContiguousArray` and `ArraySlice` hash `UInt8` and `Int8` elements
// by feeding all of their bytes into the hasher at once. That has to produce
// exactly the same hash values as feeding the count and then each element:
// `hash(into:)` is inlinable, so code compiled against either implementation
// shares hash tables with the other.

let suite = TestSuite("ArrayByteHashing")

func bytes(count: Int, seed: UInt32) -> [UInt8] {
  var state = seed
  return (0 ..< count).map { _ in
    state = state &* 1_664_525 &+ 1_013_904_223
    return UInt8(truncatingIfNeeded: state >> 24)
  }
}

let lengths = Array(0 ... 130) + [255, 256, 1023, 1024, 4097]

func elementWiseHash<C: Collection>(_ elements: C) -> Int
where C.Element: Hashable {
  var hasher = Hasher()
  hasher.combine(elements.count)
  for element in elements {
    hasher.combine(element)
  }
  return hasher.finalize()
}

func combinedHash<T: Hashable>(_ value: T) -> Int {
  var hasher = Hasher()
  hasher.combine(value)
  return hasher.finalize()
}

@_semantics("optimize.sil.specialize.generic.never")
@inline(never)
func unspecializedHashValue<T: Hashable>(_ value: T) -> Int {
  return _opaqueIdentity(value).hashValue
}

suite.test("Array<UInt8>") {
  for length in lengths {
    let array = bytes(count: length, seed: UInt32(length))
    let expected = elementWiseHash(array)
    expectEqual(expected, combinedHash(array), "length \(length)")
    expectEqual(expected, array.hashValue, "length \(length)")
    expectEqual(expected, unspecializedHashValue(array), "length \(length)")
  }
}

suite.test("Array<Int8>") {
  for length in lengths {
    let array = bytes(count: length, seed: UInt32(length)).map {
      Int8(bitPattern: $0)
    }
    let expected = elementWiseHash(array)
    expectEqual(expected, combinedHash(array), "length \(length)")
    expectEqual(expected, array.hashValue, "length \(length)")
    expectEqual(expected, unspecializedHashValue(array), "length \(length)")
  }
}

suite.test("ContiguousArray<UInt8>") {
  for length in lengths {
    let array = ContiguousArray(bytes(count: length, seed: UInt32(length)))
    let expected = elementWiseHash(array)
    expectEqual(expected, combinedHash(array), "length \(length)")
    expectEqual(expected, unspecializedHashValue(array), "length \(length)")
  }
}

suite.test("ArraySlice<UInt8>") {
  for length in lengths {
    // Slices that don't start at index 0.
    let base = bytes(count: length + 3, seed: UInt32(length))
    let slice = base[1 ..< length + 1]
    let expected = elementWiseHash(slice)
    expectEqual(expected, combinedHash(slice), "length \(length)")
    expectEqual(expected, unspecializedHashValue(slice), "length \(length)")
  }
}

suite.test("Array<UInt8>/MidStream") {
  // The bytes start and end in the middle of the hasher's 8-byte buffer.
  for length in lengths {
    let array = bytes(count: length, seed: UInt32(length))
    var expected = Hasher()
    expected.combine(UInt8(1))
    expected.combine(array.count)
    for byte in array {
      expected.combine(byte)
    }
    expected.combine(UInt16(2))
    var actual = Hasher()
    actual.combine(UInt8(1))
    actual.combine(array)
    actual.combine(UInt16(2))
    expectEqual(expected.finalize(), actual.finalize(), "length \(length)")
  }
}

suite.test("Array<UInt8>/Hashable") {
  checkHashable(
    [[], [0], [0, 0], [1, 0], [0, 1], [UInt8](repeating: 0xff, count: 9)]
      as [[UInt8]],
    equalityOracle: { $0 == $1 })
  checkHashable(
    [[], [0], [0, 0], [-1, 0], [0, -1], [Int8](repeating: -1, count: 9)]
      as [[Int8]],
    equalityOracle: { $0 == $1 })
}

runAllTests()
