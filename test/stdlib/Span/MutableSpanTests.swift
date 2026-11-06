//===--- MutableSpanTests.swift -------------------------------------------===//
//
// This source file is part of the Swift.org open source project
//
// Copyright (c) 2025 - 2026 Apple Inc. and the Swift project authors
// Licensed under Apache License v2.0 with Runtime Library Exception
//
// See https://swift.org/LICENSE.txt for license information
// See https://swift.org/CONTRIBUTORS.txt for the list of Swift project authors
//
//===----------------------------------------------------------------------===//

// RUN: %target-run-stdlib-swift(-enable-experimental-feature Lifetimes)

// REQUIRES: swift_feature_Lifetimes
// REQUIRES: executable_test
// XFAIL: swift_test_mode_optimize_none_with_opaque_values

import StdlibUnittest

var suite = TestSuite("MutableSpan Tests")
defer { runAllTests() }

suite.test("Initialize with ordinary element")
.skip(.custom(
  { if #available(SwiftStdlib 6.2, *) { false } else { true } },
  reason: "Requires Swift 6.2's standard library"
))
.code {
  guard #available(SwiftStdlib 6.2, *) else { return }
  
  let capacity = 4
  var s = (0..<capacity).map({ "\(#file)+\(#function)--\($0)" })
  s.withUnsafeMutableBufferPointer {
    var b = MutableSpan(_unsafeElements: $0)
    expectEqual(b.count, $0.count)

    b = MutableSpan()
    expectEqual(b.count, 0)
  }
}

suite.test("Initialize with BitwiseCopyable element")
.skip(.custom(
  { if #available(SwiftStdlib 6.2, *) { false } else { true } },
  reason: "Requires Swift 6.2's standard library"
))
.code {
  guard #available(SwiftStdlib 6.2, *) else { return }
  
  let capacity = 4
  var a = Array(0..<capacity)
  a.withUnsafeMutableBufferPointer {
    let b = MutableSpan(_unsafeElements: $0)
    let c = b.count
    expectEqual(c, $0.count)
  }

  a.withUnsafeMutableBytes {
    let (rp, bc) = ($0.baseAddress!, $0.count)
    let b = MutableSpan<UInt>(_unsafeStart: rp, byteCount: bc)
    expectEqual(b.count, capacity)

    let stride = MemoryLayout<Int>.stride
    let r = MutableSpan<Int8>(_unsafeBytes: $0.dropFirst(stride))
    expectEqual(r.count, (capacity-1)*stride)
    expectEqual(r.count, bc-stride)
  }

  let v = UnsafeMutableRawBufferPointer(start: nil, count: 0)
  let m = MutableSpan<Int>(_unsafeBytes: v)
  expectEqual(m.count, 0)
}

suite.test("isEmpty")
.skip(.custom(
  { if #available(SwiftStdlib 6.2, *) { false } else { true } },
  reason: "Requires Swift 6.2's standard library"
))
.code {
  guard #available(SwiftStdlib 6.2, *) else { return }
  
  var array = [0, 1, 2]
  array.withUnsafeMutableBufferPointer {
    let span = MutableSpan(_unsafeElements: $0)
    let e = span.isEmpty
    expectFalse(e)
  }

  array = []
  array.withUnsafeMutableBufferPointer {
    let span = MutableSpan(_unsafeElements: $0)
    let e = span.isEmpty
    expectTrue(e)
  }
}

suite.test("Span from MutableSpan")
.skip(.custom(
  { if #available(SwiftStdlib 6.2, *) { false } else { true } },
  reason: "Requires Swift 6.2's standard library"
))
.code {
  guard #available(SwiftStdlib 6.2, *) else { return }
  
  var array = [0, 1, 2]
  array.withUnsafeMutableBufferPointer {
    let mutable = MutableSpan(_unsafeElements: $0)
    let immutable  = Span(_mutableSpan: mutable)
    expectEqual(mutable.count, immutable.count)
  }
}

suite.test("RawSpan from MutableSpan")
.skip(.custom(
  { if #available(SwiftStdlib 6.2, *) { false } else { true } },
  reason: "Requires Swift 6.2's standard library"
))
.code {
  guard #available(SwiftStdlib 6.2, *) else { return }
  
  let count = 4
  var array = Array(0..<count)
  array.withUnsafeMutableBufferPointer {
    let (p, c) = ($0.baseAddress!, $0.count)
    let span = MutableSpan(_unsafeStart: p, count: c)
    let bytes  = span.bytes
    expectEqual(bytes.byteCount, count*MemoryLayout<Int>.stride)
    let v = bytes.unsafeLoad(
      fromByteOffset: MemoryLayout<Int>.stride, as: Int.self
    )
    expectEqual(v, 1)
  }
}

suite.test("MutableRawSpan from MutableSpan")
.require(.stdlib_6_2).code {
  guard #available(SwiftStdlib 6.2, *) else { return }

  let count = 4
  var array = Array(0..<count)
  expectEqual(array[0], 0)
  array.withUnsafeMutableBufferPointer {
    let (p, c) = ($0.baseAddress!, $0.count)
    var span = MutableSpan(_unsafeStart: p, count: c)
    var bytes  = span.mutableBytes
    expectEqual(bytes.byteCount, count*MemoryLayout<Int>.stride)
    bytes.storeBytes(of: 1, as: Int.self)
  }
  expectEqual(array[0], 1)
}

suite.test("indices property")
.skip(.custom(
  { if #available(SwiftStdlib 6.2, *) { false } else { true } },
  reason: "Requires Swift 6.2's standard library"
))
.code {
  guard #available(SwiftStdlib 6.2, *) else { return }
  
  let capacity = 4
  var a = Array(0..<capacity)
  a.withUnsafeMutableBufferPointer {
    let view = MutableSpan(_unsafeElements: $0)
    expectEqual(view.count, view.indices.count)
    let equal = view.indices.elementsEqual(0..<view.count)
    expectTrue(equal)
  }
}

suite.test("IndexingSubscript")
.skip(.custom(
  { if #available(SwiftStdlib 6.2, *) { false } else { true } },
  reason: "Requires Swift 6.2's standard library"
))
.code {
  guard #available(SwiftStdlib 6.2, *) else { return }

  let capacity = 4
  var a = Array(0..<capacity)
  a.withUnsafeMutableBufferPointer {
    [first = a.first] in
    var v = MutableSpan(_unsafeElements: $0)
    expectEqual(v[0], first)

    v[0] += 1
    expectEqual(v[0], first?.advanced(by: 1))
  }

  var b = a.map(String.init)
  b.withUnsafeMutableBufferPointer {
    [first = b.first] in
    var v = MutableSpan(_unsafeElements: $0)
    expectEqual(v[0], first)

    v[0].append("!")
    expectEqual(v[0], first.map({$0+"!"}))
  }
}

suite.test("withUnsafeBufferPointer")
.require(.stdlib_6_2).code {
  let capacity = 10
  var a = ContiguousArray(0..<10)
  a.withUnsafeMutableBufferPointer {
    let span = MutableSpan(_unsafeElements: $0)
    span.withUnsafeBufferPointer {
      expectEqual($0.count, capacity)
      for i in $0.indices {
        expectEqual($0[i], i)
      }
    }

    let empty0 = UnsafeBufferPointer(start: $0.baseAddress, count: 0)
    let emptySpan = Span(_unsafeElements: empty0)
    emptySpan.withUnsafeBufferPointer {
      expectEqual($0.count, 0)
      expectNotNil($0.baseAddress)
    }
  }
}

suite.test("withUnsafeBytes")
.skip(.custom(
  { if #available(SwiftStdlib 6.2, *) { false } else { true } },
  reason: "Requires Swift 6.2's standard library"
))
.code {
  guard #available(SwiftStdlib 6.2, *) else { return }

  let capacity: UInt8 = 64
  var a = Array(0..<capacity)
  let i = Int.random(in: a.indices)
  a.withUnsafeMutableBufferPointer {
    let view = MutableSpan(_unsafeElements: $0)
    view.withUnsafeBytes {
      expectEqual($0.load(fromByteOffset: i, as: UInt8.self), $0[i])
    }
  }
}

suite.test("withUnsafeMutableBufferPointer")
.require(.stdlib_6_2).code {
  let capacity = 10
  var a = Array(0..<capacity)
  guard let i = expectNotNil(a.indices.last) else { return }
  a.withUnsafeMutableBufferPointer {
    var span = MutableSpan(_unsafeElements: $0)
    span.withUnsafeMutableBufferPointer {
      expectEqual($0.count, capacity)
      $0[i] += 1
    }

    let empty0 = UnsafeMutableBufferPointer(start: $0.baseAddress, count: 0)
    var emptySpan = MutableSpan(_unsafeElements: empty0)
    emptySpan.withUnsafeMutableBufferPointer {
      expectEqual($0.count, 0)
      expectNotNil($0.baseAddress)
    }
  }
  expectEqual(a[i], i+1)
}

suite.test("withUnsafeMutableBytes")
.skip(.custom(
  { if #available(SwiftStdlib 6.2, *) { false } else { true } },
  reason: "Requires Swift 6.2's standard library"
))
.code {
  guard #available(SwiftStdlib 6.2, *) else { return }

  let capacity: UInt8 = 64
  var a = Array(0..<capacity)
  let i = Int.random(in: a.indices)
  a.withUnsafeMutableBufferPointer {
    var view = MutableSpan(_unsafeElements: $0)
    view.withUnsafeMutableBytes {
      $0.storeBytes(of: UInt8(i+1), toByteOffset: i, as: UInt8.self)
    }

    let empty0 = UnsafeMutableBufferPointer(start: $0.baseAddress, count: 0)
    var emptySpan = MutableSpan(_unsafeElements: empty0)
    emptySpan.withUnsafeMutableBytes {
      expectEqual($0.count, 0)
      expectNotNil($0.baseAddress)
    }
  }
  expectEqual(Int(a[i]), i+1)
}

suite.test("updateAll(repeating:)")
.require(.minimumStdlib(.stdlib_6_5))
.code {
  let capacity = 8
  let originalInstances = LifetimeTracked.instances
  var a = ContiguousArray((0..<capacity).map { LifetimeTracked($0) })
  expectEqual(LifetimeTracked.instances, originalInstances + capacity)

  var span = a.mutableSpan
  span.updateAll(repeating: LifetimeTracked(100))
  expectEqual(LifetimeTracked.instances, originalInstances + 1)
  expectEqual(a.allSatisfy({ $0.value == 100 }), true)

  span = a.mutableSpan
  span.update(repeating: LifetimeTracked(200))
  expectEqual(LifetimeTracked.instances, originalInstances + 1)
  expectEqual(a.allSatisfy({ $0.value == 200 }), true)

  var empty = MutableSpan<Int>()
  empty.updateAll(repeating: .max)
  expectTrue(empty.isEmpty)
}

suite.test("updateSubrange(_:repeating:)")
.require(.minimumStdlib(.stdlib_6_5))
.code {
  let capacity = 8
  var a = ContiguousArray(0..<capacity)
  var span = a.mutableSpan
  span.updateSubrange(2..<6, repeating: -1)
  for i in 0...span.count {
    span.updateSubrange(i..<i, repeating: .min)
  }
  expectEqual(a, [0, 1, -1, -1, -1, -1, 6, 7])
}

suite.test("updateSubrange(_:repeating:), out of bounds range")
.require(.minimumStdlib(.stdlib_6_5))
.require(.crashTesting)
.code {
  var a = ContiguousArray(0..<4)
  var span = a.mutableSpan
  let range = Bool.random() ? -1..<span.count : 0..<(span.count + 1)
  expectCrashLater(withDebugMessage: "Index range out of bounds")
  span.updateSubrange(range, repeating: 0)
}

suite.test("updateAll(copying:)")
.require(.minimumStdlib(.stdlib_6_5))
.code {
  let capacity = 4
  let originalInstances = LifetimeTracked.instances
  do {
    let source = ContiguousArray((0..<capacity).map { LifetimeTracked(100+$0) })
    var a = ContiguousArray((0..<capacity).map { LifetimeTracked($0) })
    expectEqual(LifetimeTracked.instances, originalInstances + 2*capacity)

    var span = a.mutableSpan
    span.updateAll(copying: source.span)
    expectEqual(LifetimeTracked.instances, originalInstances + capacity)
    expectEqual(a.map(\.value), Array(100..<(100+capacity)))
    expectEqual(a.indices.allSatisfy({ a[$0] === source[$0] }), true)
  }
  expectEqual(LifetimeTracked.instances, originalInstances)

  var empty = MutableSpan<Int>()
  empty.updateAll(copying: Span())
  expectTrue(empty.isEmpty)
}

suite.test("updateAll(copying:) count mismatch")
.require(.minimumStdlib(.stdlib_6_5))
.require(.crashTesting)
.code {
  let count = 4
  let badCount = Bool.random() ? count - 1 : count + 1
  let source = ContiguousArray(0..<badCount)
  var b = ContiguousArray(repeating: 0, count: count)
  var span = b.mutableSpan
  expectCrashLater(
    withDebugMessage: "Source must have as many elements as the destination"
  )
  span.updateAll(copying: source.span)
}

suite.test("updateSubrange(_:copying:)")
.require(.minimumStdlib(.stdlib_6_5))
.code {
  let source = ContiguousArray([-1, -2, -3])
  var a = ContiguousArray(0..<8)
  var span = a.mutableSpan
  span.updateSubrange(4..<7, copying: source.span)
  span.updateSubrange(0..<0, copying: Span())
  expectEqual(a, [0, 1, 2, 3, -1, -2, -3, 7])
}

suite.test("updateSubrange(_:) with other range expressions")
.require(.minimumStdlib(.stdlib_6_5))
.code {
  let head = ContiguousArray([-7, -8])
  let tail = ContiguousArray([-9, -10, -11])
  let all = ContiguousArray(0..<8)
  var a = ContiguousArray(0..<8)
  var span: MutableSpan<Int>

  span = a.mutableSpan
  span.updateSubrange(1...2, repeating: -1)
  span.updateSubrange(6..., repeating: -2)
  span.updateSubrange(..<1, repeating: -3)
  expectEqual(a, [-3, -1, -1, 3, 4, 5, -2, -2])

  span = a.mutableSpan
  span.updateSubrange(3...4, copying: head.span)
  span.updateSubrange(5..., copying: tail.span)
  expectEqual(a, [-3, -1, -1, -7, -8, -9, -10, -11])

  span = a.mutableSpan
  span.updateSubrange(..., repeating: 5)
  expectEqual(a, [5, 5, 5, 5, 5, 5, 5, 5])

  span = a.mutableSpan
  span.updateSubrange(..., copying: all.span)
  expectEqual(a, [0, 1, 2, 3, 4, 5, 6, 7])
}

suite.test("updateSubrange(_:copying:), out of bounds range")
.require(.minimumStdlib(.stdlib_6_5))
.require(.crashTesting)
.code {
  var a = ContiguousArray(0..<4)
  var span = a.mutableSpan
  let range = Bool.random() ? -1..<span.count : 0..<(span.count + 1)
  let source = ContiguousArray(0..<(span.count + 1))
  expectCrashLater(withDebugMessage: "Index range out of bounds")
  span.updateSubrange(range, copying: source.span)
}

private struct NC: ~Copyable {
  let tracker: LifetimeTracked
  var value: Int { tracker.value }
  init(_ value: Int) {
    self.tracker = LifetimeTracked(value)
  }
  deinit {
    NC.deinitializations += 1
  }
  static var deinitializations = 0
}

suite.test("updateAll(moving:)")
.require(.minimumStdlib(.stdlib_6_5))
.code {
  guard #available(SwiftStdlib 6.4, *) else { return }

  let capacity = 4
  let originalInstances = LifetimeTracked.instances
  let originalDeinits = NC.deinitializations
  do {
    var destination = UniqueArray<NC>(capacity: capacity)
    for i in 0..<capacity {
      destination.append(NC(i))
    }

    var source = UniqueArray<NC>(capacity: capacity)
    for i in 0..<capacity {
      source.append(NC(100+i))
    }
    expectEqual(LifetimeTracked.instances, originalInstances + 2*capacity)

    var span = destination.mutableSpan
    source.edit {
      span.updateAll(moving: &$0)
    }
    expectEqual(source.isEmpty, true)

    for i in 0..<capacity {
      expectEqual(span[i].value, 100+i)
    }
    expectEqual(LifetimeTracked.instances, originalInstances + capacity)
    expectEqual(NC.deinitializations, originalDeinits + capacity)
  }
  expectEqual(LifetimeTracked.instances, originalInstances)

  var empty = MutableSpan<NC>()
  var emptySource = UniqueArray<NC>()
  emptySource.edit {
    empty.updateAll(moving: &$0)
  }
  expectEqual(emptySource.isEmpty, true)
}

suite.test("updateSubrange(_:moving:)")
.require(.minimumStdlib(.stdlib_6_5))
.code {
  guard #available(SwiftStdlib 6.4, *) else { return }

  let capacity = 6
  let originalInstances = LifetimeTracked.instances
  let originalDeinits = NC.deinitializations
  do {
    var destination = UniqueArray<NC>(capacity: capacity)
    for i in 0..<capacity {
      destination.append(NC(i))
    }

    var source = UniqueArray<NC>(capacity: 8)
    source.append(NC(20))
    source.append(NC(21))
    expectEqual(LifetimeTracked.instances, originalInstances + capacity + 2)

    var span = destination.mutableSpan
    source.edit {
      span.updateSubrange(2..<4, moving: &$0)
    }
    expectEqual(span[1].value, 1)
    expectEqual(span[2].value, 20)
    expectEqual(span[3].value, 21)
    expectEqual(span[4].value, 4)

    expectEqual(LifetimeTracked.instances, originalInstances + capacity)
    expectEqual(NC.deinitializations, originalDeinits + 2)

    expectEqual(source.count, 0)

    source.append(NC(30))
    source.append(NC(31))
    source.edit {
      span.updateSubrange(4..., moving: &$0)
    }
    expectEqual(span[3].value, 21)
    expectEqual(span[4].value, 30)
    expectEqual(span[5].value, 31)
    expectEqual(source.count, 0)

    for i in 0..<capacity {
      source.append(NC(40+i))
    }
    source.edit {
      span.updateSubrange(..., moving: &$0)
    }
    for i in 0..<capacity {
      expectEqual(span[i].value, 40+i)
    }
    expectEqual(source.count, 0)

    source.edit {
      span.updateSubrange(3..<3, moving: &$0)
    }
    source.edit {
      span.updateSubrange(capacity..., moving: &$0)
    }
    expectEqual(span[3].value, 43)
    expectEqual(source.count, 0)

    expectEqual(LifetimeTracked.instances, originalInstances + capacity)
    expectEqual(NC.deinitializations, originalDeinits + 2 + 2 + capacity)
  }
  expectEqual(LifetimeTracked.instances, originalInstances)
}

suite.test("updateSubrange(_:moving:), out of bounds range")
.require(.minimumStdlib(.stdlib_6_5))
.require(.crashTesting)
.code {
  guard #available(SwiftStdlib 6.4, *) else { return }

  var destination = UniqueArray<Int>(copying: 0..<4)
  var span = destination.mutableSpan
  let range = Bool.random() ? -1..<span.count : 0..<(span.count + 1)
  var source = UniqueArray<Int>(copying: 0..<(span.count + 1))
  expectCrashLater(withDebugMessage: "Index range out of bounds")
  source.edit {
    span.updateSubrange(range, moving: &$0)
  }
}

suite.test("updateAll(moving:) count mismatch")
.require(.minimumStdlib(.stdlib_6_5))
.require(.crashTesting)
.code {
  guard #available(SwiftStdlib 6.4, *) else { return }

  let count = 4
  let badCount = Bool.random() ? count - 1 : count + 1
  var destination = UniqueArray<Int>(copying: 0..<count)
  var source = UniqueArray<Int>(copying: 0..<badCount)
  var span = destination.mutableSpan
  expectCrashLater(
    withDebugMessage: "Source must have as many elements as the destination"
  )
  source.edit {
    span.updateAll(moving: &$0)
  }
}

suite.test("updateElements(startingAt:copyingAll:)")
.require(.minimumStdlib(.stdlib_6_5))
.code {
  guard #available(SwiftStdlib 6.4, *) else { return }

  let capacity = 8
  let source = ContiguousArray(0..<4)
  let elements = source.span
  let more: [2 of Int] = [8, 9]
  let empty = Span<Int>()

  var a = ContiguousArray(repeating: -1, count: capacity)
  var span = a.mutableSpan

  var index = 2
  span.updateElements(startingAt: &index, copyingAll: elements)
  expectEqual(index, 6)
  span.updateElements(startingAt: &index, copyingAll: more)
  expectEqual(index, capacity)

  span.updateElements(startingAt: &index, copyingAll: empty)
  expectEqual(index, capacity)

  expectEqual(a, [-1, -1, 0, 1, 2, 3, 8, 9])
}

suite.test("updateElements(startingAt:copyingAll:), returning the end index")
.require(.minimumStdlib(.stdlib_6_5))
.code {
  guard #available(SwiftStdlib 6.4, *) else { return }

  let source = ContiguousArray(0..<4)
  let more: [2 of Int] = [8, 9]

  var a = ContiguousArray(repeating: -1, count: 8)
  var span = a.mutableSpan

  var end = span.updateElements(startingAt: 2, copyingAll: source.span)
  expectEqual(end, 6)
  end = span.updateElements(startingAt: end, copyingAll: more)
  expectEqual(end, 8)

  expectEqual(a, [-1, -1, 0, 1, 2, 3, 8, 9])
}

private struct IterableSequence: Sequence, Iterable {
  typealias Element = Int

  let count: Int
  func makeIterator() -> Range<Int>.Iterator {
    (0..<count).makeIterator()
  }
}

suite.test("updateElements(startingAt:copyingAll:), with Sequence as Iterable")
.require(.minimumStdlib(.stdlib_6_5))
.code {
  guard #available(SwiftStdlib 6.4, *) else { return }

  let capacity = 8
  let sequence = IterableSequence(count: capacity)

  var a = ContiguousArray(repeating: -1, count: capacity)
  var span = a.mutableSpan

  var index = 0
  span.updateElements(startingAt: &index, copyingAll: sequence)
  expectEqual(index, capacity)
  expectEqual(a.elementsEqual(0..<capacity), true)
}

suite.test("updateElements(startingAt:copyingFrom:), bad index")
.require(.minimumStdlib(.stdlib_6_5))
.require(.crashTesting)
.code {
  guard #available(SwiftStdlib 6.4, *) else { return }

  var a = ContiguousArray(repeating: 0, count: 4)
  var span = a.mutableSpan
  var index = 5
  let empty = Span<Int>()
  var iterator = empty.makeBorrowingIterator()
  expectCrashLater(withDebugMessage: "Index out of bounds")
  span.updateElements(startingAt: &index, copyingFrom: &iterator)
}

suite.test("updateElements(startingAt:copyingFrom:), negative index")
.require(.minimumStdlib(.stdlib_6_5))
.require(.crashTesting)
.code {
  guard #available(SwiftStdlib 6.4, *) else { return }

  var a = ContiguousArray(repeating: 0, count: 4)
  var span = a.mutableSpan
  var index = -1
  let source = ContiguousArray(0..<4)
  let elements = source.span
  var iterator = elements.makeBorrowingIterator()
  expectCrashLater(withDebugMessage: "Index out of bounds")
  span.updateElements(startingAt: &index, copyingFrom: &iterator)
}

suite.test("updateElements(startingAt:copyingFrom:), continuing with the iterator")
.require(.minimumStdlib(.stdlib_6_5))
.code {
  guard #available(SwiftStdlib 6.4, *) else { return }

  let source = ContiguousArray(0..<6)
  let elements = source.span
  var iterator = elements.makeBorrowingIterator()

  var first = ContiguousArray(repeating: -1, count: 6)
  var span1 = first.mutableSpan
  var index = 2
  span1.updateElements(startingAt: &index, copyingFrom: &iterator)
  expectEqual(index, 6)
  expectEqual(first, [-1, -1, 0, 1, 2, 3])

  var second = ContiguousArray(repeating: -1, count: 4)
  var span2 = second.mutableSpan
  index = 0
  span2.updateElements(startingAt: &index, copyingFrom: &iterator)
  expectEqual(index, 2)
  expectEqual(second, [4, 5, -1, -1])
}

private struct SourceError: Error, Equatable {}

@available(SwiftStdlib 6.4, *)
private struct ThrowingIterator
: BorrowingIteratorProtocol, ~Copyable, ~Escapable {
  typealias Element = Int
  typealias Failure = SourceError

  var _inner: Span<Int>.BorrowingIterator
  var _remaining: Int
  let _chunkSize: Int

  @_lifetime(copy inner)
  init(
    _ inner: consuming Span<Int>.BorrowingIterator,
    limit: Int,
    chunkSize: Int
  ) {
    self._inner = inner
    self._remaining = limit
    self._chunkSize = chunkSize
  }

  @_lifetime(&self)
  @_lifetime(self: copy self)
  mutating func nextSpan(maxCount: Int) throws(SourceError) -> Span<Int> {
    if _remaining <= 0 { throw SourceError() }
    let count = Swift.min(maxCount, _remaining, _chunkSize)
    let span = _inner.nextSpan(maxCount: count)
    _remaining -= span.count
    return span
  }
}

@available(SwiftStdlib 6.4, *)
private struct ThrowingIterable: Iterable, ~Copyable, ~Escapable {
  typealias Element = Int
  typealias Failure = SourceError
  typealias BorrowingIterator = ThrowingIterator

  var _span: Span<Int>
  var _limit: Int
  var _chunkSize: Int

  @_lifetime(copy span)
  init(_ span: Span<Int>, limit: Int, chunkSize: Int) {
    self._span = span
    self._limit = limit
    self._chunkSize = chunkSize
  }

  @_lifetime(borrow self)
  func makeBorrowingIterator() -> ThrowingIterator {
    ThrowingIterator(.init(_span), limit: _limit, chunkSize: _chunkSize)
  }
}

suite.test("updateElements(startingAt:copyingFrom:), source throws")
.require(.minimumStdlib(.stdlib_6_5))
.code {
  guard #available(SwiftStdlib 6.4, *) else { return }

  let values = ContiguousArray(0..<10)
  let source = ThrowingIterable(values.span, limit: 5, chunkSize: 2)

  var a = ContiguousArray(repeating: -1, count: 8)
  var span = a.mutableSpan
  var index = 2
  do throws(SourceError) {
    var iterator = source.makeBorrowingIterator()
    try span.updateElements(startingAt: &index, copyingFrom: &iterator)
    expectUnreachable()
  } catch {
    expectEqual(error, SourceError())
  }
  expectEqual(index, 7)
  expectEqual(a, [-1, -1, 0, 1, 2, 3, 4, -1])

  var b = ContiguousArray(repeating: -1, count: 5)
  var full = b.mutableSpan
  index = 0
  do throws(SourceError) {
    var iterator = source.makeBorrowingIterator()
    try full.updateElements(startingAt: &index, copyingFrom: &iterator)
    expectEqual(index, 5)
    expectEqual(b, [0, 1, 2, 3, 4])

    do throws(SourceError) {
      _ = try iterator.nextSpan()
      expectUnreachable()
    } catch {
      expectEqual(error, SourceError())
    }
  } catch {
    expectUnreachable()
  }
}

suite.test("updateElements(startingAt:copyingAll:), source longer than destination")
.require(.minimumStdlib(.stdlib_6_5))
.require(.crashTesting)
.code {
  guard #available(SwiftStdlib 6.4, *) else { return }

  let source: [5 of Int] = [0, 1, 2, 3, 4]
  var a = ContiguousArray(repeating: -1, count: 6)
  var span = a.mutableSpan
  var index = 2
  expectCrashLater(
    withDebugMessage: "Source has more elements than the destination can contain"
  )
  span.updateElements(startingAt: &index, copyingAll: source)
}

suite.test("updateElements(startingAt:copyingAll:), source throws when checking for more elements")
.require(.minimumStdlib(.stdlib_6_5))
.code {
  guard #available(SwiftStdlib 6.4, *) else { return }

  let values = ContiguousArray(0..<10)
  let source = ThrowingIterable(values.span, limit: 5, chunkSize: 2)

  var a = ContiguousArray(repeating: -1, count: 7)
  var span = a.mutableSpan
  var index = 2
  do throws(SourceError) {
    try span.updateElements(startingAt: &index, copyingAll: source)
    expectUnreachable()
  } catch {
    expectEqual(error, SourceError())
  }
  expectEqual(index, 7)
  expectEqual(a, [-1, -1, 0, 1, 2, 3, 4])
}

suite.test("span property")
.skip(.custom(
  { if #available(SwiftStdlib 6.2, *) { false } else { true } },
  reason: "Requires Swift 6.2's standard library"
))
.code {
  guard #available(SwiftStdlib 6.2, *) else { return }

  let count = 8
  let b = UnsafeMutableBufferPointer<Int>.allocate(capacity: count)
  _ = b.initialize(fromContentsOf: 0..<count)
  defer { b.deallocate() }
  let e = UnsafeBufferPointer<Int>(start: nil, count: 0)
  defer { _ = e }

  var m = MutableSpan<Int>(_unsafeElements: b)
  m[0] = 100
  expectEqual(m.count, count)
  expectEqual(m[0], 100)

  var s = m.span
  expectEqual(s.count, m.count)
  expectEqual(s[0], m[0])

  // we're done using `s` before it gets reassigned
  m.update(repeating: 7)

  s = m.span

//    m[0] = -1 // exclusivity violation

  expectEqual(s.count, m.count)
  expectEqual(s[0], m[0])
}

suite.test("swapAt")
.skip(.custom(
  { if #available(SwiftStdlib 6.2, *) { false } else { true } },
  reason: "Requires Swift 6.2's standard library"
))
.code {
  guard #available(SwiftStdlib 6.2, *) else { return }

  let count = 8
  var array = Array(0..<count)
  array.withUnsafeMutableBufferPointer {
    var m = MutableSpan(_unsafeElements: $0)
    for i in 0..<(count/2) {
      m.swapAt(i, count - i - 1)
    }
  }

  expectEqual(array, (0..<count).reversed())
}

suite.test("_mutatingExtracting()")
.require(.minimumStdlib(.stdlib_6_2))
.code {
  let capacity = 4
  var b = (0..<capacity).map(Int8.init)
  b.withUnsafeMutableBufferPointer {
    var span = MutableSpan(_unsafeElements: $0)

    var sub = span._mutatingExtracting(0..<2)
    expectEqual(sub.count, 2)
    expectEqual(sub[0], 0)

    sub = span._mutatingExtracting(..<2)
    expectEqual(sub.count, 2)
    expectEqual(sub[0], 0)

    sub = span._mutatingExtracting(...)
    expectEqual(sub.count, 4)
    expectEqual(sub[0], 0)

    sub = span._mutatingExtracting(2...)
    expectEqual(sub.count, 2)
    expectEqual(sub[0], 2)

    sub = span._mutatingExtracting(1...2)
    expectEqual(sub.count, 2)
    expectEqual(sub[0], 1)
  }
}

suite.test("_mutatingExtracting() bounds checking")
.require(.minimumStdlib(.stdlib_6_2))
.require(.crashTesting)
.crashOutputMatches("Index range out of bounds", when: _isDebugAssertConfiguration())
.code {
  var b: ContiguousArray<Int> = [1, 2, 3, 4]
  var span = b.mutableSpan
  expectCrashLater()
  _ = span._mutatingExtracting(2 ..< .max)
}

suite.test("_consumingExtracting()")
.require(.minimumStdlib(.stdlib_6_2))
.code {
  let c = 16
  let b = UnsafeMutableBufferPointer<Int8>.allocate(capacity: c)
  defer { b.deallocate() }
  _ = b.initialize(fromContentsOf: 0..<Int8(c))

  var span = b.mutableSpan._consumingExtracting(0..<2)
  expectEqual(span.count, 2)
  expectEqual(span[0], 0)

  span = b.mutableSpan._consumingExtracting(..<2)
  expectEqual(span.count, 2)
  expectEqual(span[0], 0)

  span = b.mutableSpan._consumingExtracting(...)
  expectEqual(span.count, c)
  expectEqual(span[0], 0)

  span = b.mutableSpan._consumingExtracting(2...)
  expectEqual(span.count, c-2)
  expectEqual(span[0], 2)

  span = b.mutableSpan._consumingExtracting(1...2)
  expectEqual(span.count, 2)
  expectEqual(span[0], 1)
}

suite.test("_consumingExtracting() bounds checking")
.require(.minimumStdlib(.stdlib_6_2))
.require(.crashTesting)
.crashOutputMatches("Index range out of bounds", when: _isDebugAssertConfiguration())
.code {
  var b: ContiguousArray<Int> = [1, 2, 3, 4]
  let span = b.mutableSpan
  expectCrashLater()
  _ = span._consumingExtracting(2 ..< .max)
}

suite.test("_mutatingExtracting(unchecked:)")
.require(.minimumStdlib(.stdlib_6_2))
.code {
  let capacity = 32
  var b = (0..<capacity).map(UInt8.init)
  b.withUnsafeMutableBufferPointer {
    var span = MutableSpan(_unsafeElements: $0.prefix(8))
    let beyond = span._mutatingExtracting(unchecked: 16...23)
    expectEqual(beyond.count, 8)
    let fromBeyond = beyond[0]
    expectEqual(fromBeyond, 16)
  }
}

suite.test("_consumingExtracting(unchecked:)")
.require(.minimumStdlib(.stdlib_6_2))
.code {
  let capacity = 32
  var b = (0..<capacity).map(UInt8.init)
  b.withUnsafeMutableBufferPointer {
    let span = MutableSpan(_unsafeElements: $0.prefix(8))
    let beyond = span._consumingExtracting(unchecked: 16...23)
    expectEqual(beyond.count, 8)
    expectEqual(beyond[0], 16)
  }
}

suite.test("_mutatingExtracting prefixes")
.require(.minimumStdlib(.stdlib_6_2))
.code {
  let capacity = 4
  var a = Array(0..<UInt8(capacity))
  a.withUnsafeMutableBufferPointer {
    var prefix: MutableSpan<UInt8>
    var span = MutableSpan(_unsafeElements: $0)
    expectEqual(span.count, capacity)

    prefix = span._mutatingExtracting(first: 1)
    expectEqual(prefix[0], 0)

    prefix = span._mutatingExtracting(first: capacity)
    expectEqual(prefix[capacity-1], UInt8(capacity-1))

    prefix = span._mutatingExtracting(first: capacity + 5)
    expectEqual(prefix.count, capacity)

    prefix = span._mutatingExtracting(droppingLast: capacity)
    expectEqual(prefix.isEmpty, true)

    prefix = span._mutatingExtracting(droppingLast: 1)
    expectEqual(prefix[capacity-2], UInt8(capacity-2))

    prefix = span._mutatingExtracting(droppingLast: capacity + 5)
    expectEqual(prefix.count, 0)
  }

  do {
    let b = UnsafeMutableBufferPointer<Int>(start: nil, count: 0)
    var span = MutableSpan(_unsafeElements: b)
    expectEqual(span.count, b.count)
    expectEqual(span._mutatingExtracting(first: 1).count, b.count)
    expectEqual(span._mutatingExtracting(droppingLast: 1).count, b.count)
  }
}

suite.test("_mutatingExtracting(first:) bound checking")
.require(.minimumStdlib(.stdlib_6_2))
.require(.crashTesting)
.crashOutputMatches("Can't have a prefix of negative length", when: _isDebugAssertConfiguration())
.code {
  var b: ContiguousArray<UInt8> = [0, 1, 2, 3]
  var span = b.mutableSpan
  expectCrashLater()
  _ = span._mutatingExtracting(first: -1)
}

suite.test("_mutatingExtracting(droppingLast:) bound checking")
.require(.minimumStdlib(.stdlib_6_2))
.require(.crashTesting)
.crashOutputMatches("Can't drop a negative number of elements", when: _isDebugAssertConfiguration())
.code {
  var b: ContiguousArray<UInt8> = [0, 1, 2, 3]
  var span = b.mutableSpan
  expectCrashLater()
  _ = span._mutatingExtracting(droppingLast: -1)
}

suite.test("_consumingExtracting prefixes")
.require(.minimumStdlib(.stdlib_6_2))
.code {
  let capacity = 4
  var a = Array(0..<capacity)
  a.withUnsafeMutableBufferPointer {
    var span = $0.mutableSpan
    expectEqual(span.count, capacity)

    span = span._consumingExtracting(first: 1)
    expectEqual(span.count, 1)
    expectEqual(span[0], 0)

    span = $0.mutableSpan._consumingExtracting(first: capacity)
    expectEqual(span[capacity-1], capacity-1)

    span = $0.mutableSpan._consumingExtracting(first: capacity + 5)
    expectEqual(span.count, capacity)

    span = $0.mutableSpan._consumingExtracting(droppingLast: capacity)
    expectEqual(span.isEmpty, true)

    span = $0.mutableSpan._consumingExtracting(droppingLast: 1)
    expectEqual(span[capacity-2], capacity-2)

    span = $0.mutableSpan._consumingExtracting(droppingLast: capacity + 5)
    expectEqual(span.count, 0)
  }

  do {
    let b = UnsafeMutableBufferPointer<Int>(start: nil, count: 0)
    var span = b.mutableSpan
    expectEqual(span.count, b.count)
    span = b.mutableSpan._consumingExtracting(first: 1)
    expectEqual(span.count, b.count)
    span = b.mutableSpan._consumingExtracting(droppingLast: 1)
    expectEqual(span.count, b.count)
  }
}

suite.test("_consumingExtracting(first:) bound checking")
.require(.minimumStdlib(.stdlib_6_2))
.require(.crashTesting)
.crashOutputMatches("Can't have a prefix of negative length", when: _isDebugAssertConfiguration())
.code {
  var b: ContiguousArray<UInt8> = [0, 1, 2, 3]
  let span = b.mutableSpan
  expectCrashLater()
  _ = span._consumingExtracting(first: -1)
}

suite.test("_consumingExtracting(droppingLast:) bound checking")
.require(.minimumStdlib(.stdlib_6_2))
.require(.crashTesting)
.crashOutputMatches("Can't drop a negative number of elements", when: _isDebugAssertConfiguration())
.code {
  var b: ContiguousArray<UInt8> = [0, 1, 2, 3]
  let span = b.mutableSpan
  expectCrashLater()
  _ = span._consumingExtracting(droppingLast: -1)
}

suite.test("_mutatingExtracting suffixes")
.require(.minimumStdlib(.stdlib_6_2))
.code {
  let capacity = 4
  var a = Array(0..<UInt8(capacity))
  a.withUnsafeMutableBufferPointer {
    var suffix: MutableSpan<UInt8>
    var span = MutableSpan(_unsafeElements: $0)
    expectEqual(span.count, capacity)

    suffix = span._mutatingExtracting(last: capacity)
    expectEqual(suffix[0], 0)

    suffix = span._mutatingExtracting(last: capacity-1)
    expectEqual(suffix[0], 1)

    suffix = span._mutatingExtracting(last: 1)
    expectEqual(suffix[0], UInt8(capacity-1))

    suffix = span._mutatingExtracting(last: capacity + 5)
    expectEqual(suffix.count, capacity)

    suffix = span._mutatingExtracting(droppingFirst: capacity)
    expectTrue(suffix.isEmpty)

    suffix = span._mutatingExtracting(droppingFirst: 1)
    expectEqual(suffix[0], 1)

    suffix = span._mutatingExtracting(droppingFirst: capacity + 5)
    expectEqual(suffix.count, 0)
  }

  do {
    let b = UnsafeMutableBufferPointer<ObjectIdentifier>(start: nil, count: 0)
    var span = MutableSpan(_unsafeElements: b)
    expectEqual(span.count, b.count)
    expectEqual(span._mutatingExtracting(last: 1).count, b.count)
    expectEqual(span._mutatingExtracting(droppingFirst: 1).count, b.count)
  }
}

suite.test("_mutatingExtracting(last:) bound checking")
.require(.minimumStdlib(.stdlib_6_2))
.require(.crashTesting)
.crashOutputMatches("Can't have a suffix of negative length", when: _isDebugAssertConfiguration())
.code {
  var b: ContiguousArray<UInt8> = [0, 1, 2, 3]
  var span = b.mutableSpan
  expectCrashLater()
  _ = span._mutatingExtracting(last: -1)
}

suite.test("_mutatingExtracting(droppingFirst:) bound checking")
.require(.minimumStdlib(.stdlib_6_2))
.require(.crashTesting)
.crashOutputMatches("Can't drop a negative number of elements", when: _isDebugAssertConfiguration())
.code {
  var b: ContiguousArray<UInt8> = [0, 1, 2, 3]
  var span = b.mutableSpan
  expectCrashLater()
  _ = span._mutatingExtracting(droppingFirst: -1)
}

suite.test("_consumingExtracting suffixes")
.require(.minimumStdlib(.stdlib_6_2))
.code {
  let capacity = 4
  var a = Array(0..<capacity)
  a.withUnsafeMutableBufferPointer {
    var span = $0.mutableSpan
    expectEqual(span.count, capacity)

    span = span._consumingExtracting(last: capacity)
    expectEqual(span[0], 0)

    span = $0.mutableSpan._consumingExtracting(last: capacity-1)
    expectEqual(span[0], 1)

    span = $0.mutableSpan._consumingExtracting(last: 1)
    expectEqual(span[0], capacity-1)

    span = $0.mutableSpan._consumingExtracting(last: capacity + 5)
    expectEqual(span.count, capacity)

    span = $0.mutableSpan._consumingExtracting(droppingFirst: capacity)
    expectEqual(span.isEmpty, true)

    span = $0.mutableSpan._consumingExtracting(droppingFirst: 1)
    expectEqual(span[0], 1)

    span = $0.mutableSpan._consumingExtracting(droppingFirst: capacity + 5)
    expectEqual(span.count, 0)
  }

  do {
    let b = UnsafeMutableBufferPointer<AnyObject>(start: nil, count: 0)
    var span = b.mutableSpan
    expectEqual(span.count, b.count)
    span = b.mutableSpan._consumingExtracting(last: 1)
    expectEqual(span.count, b.count)
    span = b.mutableSpan._consumingExtracting(droppingFirst: 1)
    expectEqual(span.count, b.count)
  }
}

suite.test("_consumingExtracting(last:) bound checking")
.require(.minimumStdlib(.stdlib_6_2))
.require(.crashTesting)
.crashOutputMatches("Can't have a suffix of negative length", when: _isDebugAssertConfiguration())
.code {
  var b: ContiguousArray<UInt8> = [0, 1, 2, 3]
  let span = b.mutableSpan
  expectCrashLater()
  _ = span._consumingExtracting(last: -1)
}

suite.test("_consumingExtracting(droppingFirst:) bound checking")
.require(.minimumStdlib(.stdlib_6_2))
.require(.crashTesting)
.crashOutputMatches("Can't drop a negative number of elements", when: _isDebugAssertConfiguration())
.code {
  var b: ContiguousArray<UInt8> = [0, 1, 2, 3]
  let span = b.mutableSpan
  expectCrashLater()
  _ = span._consumingExtracting(droppingFirst: -1)
}

suite.test("MutableSpan from UnsafeMutableBufferPointer")
.require(.stdlib_6_2).code {
  guard #available(SwiftStdlib 6.2, *) else { return }

  let capacity = 4
  let b = UnsafeMutableBufferPointer<Int>.allocate(capacity: capacity)
  defer {
    b.deallocate()
  }
  _ = b.initialize(fromContentsOf: 0..<capacity)

  var span = b.mutableSpan
  expectEqual(span.count, capacity)

  span.swapAt(0, 3)
  span.swapAt(1, 2)

  _ = consume span

  expectTrue(b.elementsEqual((0..<capacity).reversed()))
}

suite.test("write to a local through an opaque `inout MutableSpan`")
.require(.minimumStdlib(.stdlib_6_2)).code {
  guard #available(SwiftStdlib 6.2, *) else { return }

  // Guard against https://github.com/swiftlang/swift/issues/92562 regressing.
  @inline(never)
  func update(_ span: inout MutableSpan<Int>) {
    span[0] += 1
  }

  var array: InlineArray = [42]
  var span = array.mutableSpan
  update(&span)
  _ = consume span
  expectEqual(array[0], 43)
}

suite.test("init(ofOne:)")
.require(.minimumStdlib(.stdlib_6_5)).code {
  guard #available(SwiftStdlib 6.2, *) else { return }

  var inline: InlineArray<5, UInt8> = [UInt8.zero, 1, 2, 3, 4]
  let count = inline.count

  var span = MutableSpan(ofOne: &inline)
  expectEqual(span.count, 1)
  var bytes = span.mutableBytes
  expectEqual(bytes.byteCount, count)
  for o in bytes.byteOffsets {
    let b = bytes.unsafeLoad(fromByteOffset: o, as: UInt8.self)
    bytes.storeBytes(of: b&+1, toByteOffset: o, as: UInt8.self)
  }
  _ = consume span // access through `span` formally ends here

  for i in inline.indices {
    expectEqual(Int(inline[i]), i+1)
  }
}

suite.test("init(ofOne:) integer")
.require(.minimumStdlib(.stdlib_6_5)).code {
  var value = 42

  var span = MutableSpan(ofOne: &value)
  expectEqual(span.count, 1)
  span[0] += 1

  expectEqual(span[0], 43)
  expectEqual(value, 43)
}

suite.test("init(ofOne:) integer, returned")
.require(.minimumStdlib(.stdlib_6_5)).code {
  @_lifetime(&v)
  func spanify(_ v: inout Int) -> MutableSpan<Int> {
    MutableSpan(ofOne: &v)
  }

  var i = 98
  var span = spanify(&i)
  expectEqual(span.count, 1)
  span[0] += 1
  expectEqual(span[0], 99)
  expectEqual(i, 99)
}

private func send(_: borrowing some Sendable & ~Copyable & ~Escapable) {}

private struct NCSendable: ~Copyable, Sendable {}

suite.test("Sendability")
.require(.stdlib_6_2).code {
  let buffer = UnsafeMutableBufferPointer<NCSendable>.allocate(capacity: 1)
  defer { buffer.deallocate() }
  buffer.initializeElement(at: 0, to: NCSendable())
  defer { buffer.deinitialize() }

  let span = MutableSpan(_unsafeElements: buffer)
  send(span)
}

suite.test("init(mutating:)")
.require(.stdlib_6_4).code {
  let capacity = 4
  var array = ContiguousArray(0..<capacity)
  array.withUnsafeMutableBytes {
    expectEqual($0.count, capacity * MemoryLayout<Int>.stride)
    var mutableBytes = unsafe MutableRawSpan(_unsafeBytes: $0)
    var typed = MutableSpan<Int>(mutating: &mutableBytes)
    expectEqual(typed.count, capacity)
    for i in 0..<capacity {
      typed[i] = i+1
    }
  }
  for i in 0..<capacity {
    expectEqual(array[i], i+1)
  }
}

suite.test("init(mutating:) traps on misaligned pointer")
.require(.crashTesting)
.require(.stdlib_6_4).code {
  let buffer = UnsafeMutableRawBufferPointer.allocate(
    byteCount: MemoryLayout<Int>.stride * 2 + 1,
    alignment: MemoryLayout<Int>.alignment
  )
  defer { unsafe buffer.deallocate() }
  let misaligned = unsafe UnsafeMutableRawBufferPointer(
    start: buffer.baseAddress! + 1,
    count: MemoryLayout<Int>.stride * 2
  )
  _ = unsafe misaligned.initializeMemory(
    as: UInt8.self, fromContentsOf: repeatElement(0, count: misaligned.count)
  )
  var raw = unsafe MutableRawSpan(_unsafeBytes: misaligned)

  expectCrashLater()
  _ = MutableSpan<Int>(mutating: &raw)
}

suite.test("init(mutating:) traps on byteCount not multiple of stride")
.require(.crashTesting)
.require(.stdlib_6_4).code {
  let buffer = UnsafeMutableRawBufferPointer.allocate(
    byteCount: MemoryLayout<Int>.stride + 1,
    alignment: MemoryLayout<Int>.alignment
  )
  defer { unsafe buffer.deallocate() }
  _ = unsafe buffer.initializeMemory(
    as: UInt8.self, fromContentsOf: repeatElement(0, count: buffer.count)
  )
  var raw = unsafe MutableRawSpan(_unsafeBytes: buffer)

  expectCrashLater()
  _ = MutableSpan<Int>(mutating: &raw)
}

suite.test("init(mutableBytes:)")
.require(.stdlib_6_4).code {
  let capacity = 4
  var array = ContiguousArray(0..<capacity)
  array.withUnsafeMutableBytes {
    expectEqual($0.count, capacity * MemoryLayout<Int>.stride)
    let rawSpan = unsafe MutableRawSpan(_unsafeBytes: $0)
    var typed = MutableSpan<Int>(mutableBytes: rawSpan)
    expectEqual(typed.count, capacity)
    for i in 0..<capacity {
      typed[i] = i+1
    }
  }
  for i in 0..<capacity {
    expectEqual(array[i], i+1)
  }
}

suite.test("init(mutableBytes:) traps on misaligned pointer")
.require(.crashTesting)
.require(.stdlib_6_4).code {
  let buffer = UnsafeMutableRawBufferPointer.allocate(
    byteCount: MemoryLayout<Int>.stride * 2 + 1,
    alignment: MemoryLayout<Int>.alignment
  )
  defer { unsafe buffer.deallocate() }
  let misaligned = unsafe UnsafeMutableRawBufferPointer(
    start: buffer.baseAddress! + 1,
    count: MemoryLayout<Int>.stride * 2
  )
  _ = unsafe misaligned.initializeMemory(
    as: UInt8.self, fromContentsOf: repeatElement(0, count: misaligned.count)
  )
  let raw = unsafe MutableRawSpan(_unsafeBytes: misaligned)

  expectCrashLater()
  _ = MutableSpan<Int>(mutableBytes: raw)
}

suite.test("init(mutableBytes:) traps on byteCount not multiple of stride")
.require(.crashTesting)
.require(.stdlib_6_4).code {
  let buffer = UnsafeMutableRawBufferPointer.allocate(
    byteCount: MemoryLayout<Int>.stride + 1,
    alignment: MemoryLayout<Int>.alignment
  )
  defer { unsafe buffer.deallocate() }
  _ = unsafe buffer.initializeMemory(
    as: UInt8.self, fromContentsOf: repeatElement(0, count: buffer.count)
  )
  let raw = unsafe MutableRawSpan(_unsafeBytes: buffer)

  expectCrashLater()
  _ = MutableSpan<Int>(mutableBytes: raw)
}

suite.test("init(mutating:) with 1-byte elements")
.require(.minimumStdlib(.stdlib_6_4)).code {
  let buf = UnsafeMutableRawBufferPointer.allocate(byteCount: 8, alignment: 8)
  defer { unsafe buf.deallocate() }
  _ = unsafe buf.initializeMemory(as: UInt8.self, fromContentsOf: 0..<8)
  var raw = unsafe MutableRawSpan(_unsafeBytes: buf[1..<6])

  var signed = MutableSpan<Int8>(mutating: &raw)
  expectEqual(signed.count, 5)
  expectEqual(signed[4], 5)
  signed[0] = -1
  expectEqual(unsafe buf[1], 0xff)

  var empty = MutableRawSpan()
  expectEqual(MutableSpan<Int8>(mutating: &empty).count, 0)
}

suite.test("init(mutableBytes:) with 1-byte elements")
.require(.minimumStdlib(.stdlib_6_4)).code {
  let buf = UnsafeMutableRawBufferPointer.allocate(byteCount: 8, alignment: 8)
  defer { unsafe buf.deallocate() }
  _ = unsafe buf.initializeMemory(as: UInt8.self, fromContentsOf: 0..<8)
  let raw = unsafe MutableRawSpan(_unsafeBytes: buf[1..<6])

  var signed = MutableSpan<Int8>(mutableBytes: raw)
  expectEqual(signed.count, 5)
  expectEqual(signed[4], 5)
  signed[0] = -1
  expectEqual(unsafe buf[1], 0xff)

  expectEqual(MutableSpan<Int8>(mutableBytes: MutableRawSpan()).count, 0)
}

suite.test("safe bytes property")
.require(.stdlib_6_4).code {
  let capacity = 4
  var array = ContiguousArray(0..<capacity)
  let first = {
    let bytes = $0.bytes
    expectEqual(bytes.byteCount, capacity * MemoryLayout<Int>.stride)
    return bytes.load(fromByteOffset: 0, as: Int.self)
  }(array.mutableSpan)

  expectEqual(first, array[0])
}

suite.test("safe mutableBytes property")
.require(.stdlib_6_4).code {
  let capacity = 4
  var array = ContiguousArray(0..<capacity)
  expectEqual(array[0], 0)

  _ = { (span: consuming MutableSpan) in
    var bytes = span.mutableBytes
    expectEqual(bytes.byteCount, capacity * MemoryLayout<Int>.stride)
    bytes.storeBytes(of: 42, toByteOffset: 0, as: Int.self)
  }(array.mutableSpan)
  expectEqual(array[0], 42)
}

suite.test("Equatable and Hashable")
.require(.stdlib_6_5).code {
  guard #available(SwiftStdlib 6.5, *) else { return }

  var array1 = Array(0..<4)
  var array2 = Array(0..<4)
  var array3 = Array(0..<3)
  var span1 = array1.mutableSpan
  let span2 = array2.mutableSpan
  let span3 = array3.mutableSpan

  checkEquatableHashable(expectedEqual: true, span1, span1)
  checkEquatableHashable(expectedEqual: true, span1, span2)
  checkEquatableHashable(expectedEqual: false, span1, span3)
  span1[3] = 42
  checkEquatableHashable(expectedEqual: false, span1, span2)
  span1[3] = 3
  checkEquatableHashable(expectedEqual: true, span1, span2)

  var empty: [Int] = []
  checkEquatableHashable(
    expectedEqual: true, MutableSpan<Int>(), empty.mutableSpan
  )
}

private struct NCInt: ~Copyable, Hashable {
  var value: Int
}

suite.test("Equatable and Hashable with noncopyable elements")
.require(.stdlib_6_5).code {
  guard #available(SwiftStdlib 6.5, *) else { return }

  var array1: [3 of NCInt] = [NCInt(value: 0), NCInt(value: 1), NCInt(value: 2)]
  var array2: [3 of NCInt] = [NCInt(value: 0), NCInt(value: 1), NCInt(value: 2)]
  var span1 = array1.mutableSpan
  let span2 = array2.mutableSpan
  checkEquatableHashable(expectedEqual: true, span1, span2)
  span1[0].value = 42
  checkEquatableHashable(expectedEqual: false, span1, span2)
}

suite.test("hash(into:) includes the count")
.require(.stdlib_6_5).code {
  guard #available(SwiftStdlib 6.5, *) else { return }

  // Hashing [0, 1] then [2] vs [0] then [1, 2]
  var array1 = Array(0..<3)
  var array2 = Array(0..<3)
  var span1 = array1.mutableSpan
  var span2 = array2.mutableSpan
  expectTrue(span1 == span2)

  var hasher1 = Hasher()
  hasher1.combine(span1._mutatingExtracting(0..<2))
  hasher1.combine(span1._mutatingExtracting(2..<3))
  var hasher2 = Hasher()
  hasher2.combine(span2._mutatingExtracting(0..<1))
  hasher2.combine(span2._mutatingExtracting(1..<3))
  expectNotEqual(hasher1.finalize(), hasher2.finalize())
}
