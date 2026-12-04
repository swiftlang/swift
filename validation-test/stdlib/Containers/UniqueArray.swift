//===--- UniqueArray.swift ------------------------------------------------===//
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

// RUN: %target-run-stdlib-swift

// REQUIRES: executable_test
// XFAIL: swift_test_mode_optimize_none_with_opaque_values

import StdlibUnittest
import StdlibCollectionUnittest

var suite = TestSuite("UniqueArray")
defer { runAllTests() }

// MARK: - Test support

/// A description of the shape of an array: how many elements it can hold, and
/// how many of those slots are initialized.
struct ArrayLayout: CustomStringConvertible {
  var capacity: Int
  var count: Int

  init(capacity: Int, count: Int) {
    precondition(count >= 0 && count <= capacity)
    self.capacity = capacity
    self.count = count
  }

  var description: String { "(capacity: \(capacity), count: \(count))" }
}

struct Trace: CustomStringConvertible {
  /// A label with the source position of the current test.
  struct Entry: CustomStringConvertible {
    var label: String
    var file: String
    var line: UInt
    var description: String { "\(label) (\(file):\(line))" }
  }

  var entries: [Entry] = []
  var description: String {
    entries.map(\.description).joined(separator: ", ")
  }

  mutating func push(_ label: String, file: String, line: UInt) {
    entries.append(Entry(label: label, file: file, line: line))
  }
  @discardableResult mutating func pop() -> Entry { entries.removeLast() }
}

var trace = Trace()

/// Run the closure with an item added pushed on to the trace. If the closure
/// throws, print the trace before the error propagates.
func withTraceEntry<E: Error, R: ~Copyable>(
  _ label: String,
  file: String = #file,
  line: UInt = #line,
  _ body: () throws(E) -> R
) throws(E) -> R {
  trace.push(label, file: file, line: line)
  var done = false
  defer {
    if !done {
      print("Throwing trace: \(trace)")
    }
    trace.pop()
  }
  let result = try body()
  done = true
  return result
}

/// Run the closure for all values of `items`, with the current value recorded
/// in the test trace.
func withEvery<S: Sequence, E: Error>(
  _ label: String,
  in items: S,
  file: String = #file,
  line: UInt = #line,
  run body: (S.Element) throws(E) -> Void
) throws(E) {
  for item in items {
    try withTraceEntry(
      "\(label): \(item)", file: file, line: line
    ) { () throws(E) in
      try body(item)
    }
  }
}

/// Run the closure once for every subrange of `bounds` (including empty ones),
/// with the current range recorded in the trace.
func withEveryRange<E: Error>(
  _ label: String,
  in bounds: Range<Int>,
  file: String = #file,
  line: UInt = #line,
  run body: (Range<Int>) throws(E) -> Void
) throws(E) {
  for lowerBound in bounds.lowerBound ... bounds.upperBound {
    for upperBound in lowerBound ... bounds.upperBound {
      let range = lowerBound ..< upperBound
      try withTraceEntry(
        "\(label): \(range)", file: file, line: line
      ) { () throws(E) in
        try body(range)
      }
    }
  }
}

/// Run the closure once for each of a representative set of array layouts that
/// have one of the given capacities. The current layout is recorded in
/// the trace.
func withSomeArrayLayouts<E: Error>(
  _ label: String,
  ofCapacities capacities: [Int],
  file: String = #file,
  line: UInt = #line,
  run body: (ArrayLayout) throws(E) -> Void
) throws(E) {
  for capacity in capacities {
    var counts: Set<Int> = [0, capacity, capacity / 2]
    if capacity >= 1 {
      counts.insert(1)
      counts.insert(capacity - 1)
    }
    if capacity >= 2 {
      counts.insert(2)
      counts.insert(capacity - 2)
    }
    for count in counts.sorted() {
      let layout = ArrayLayout(capacity: capacity, count: count)
      try withTraceEntry("\(label): \(layout)", file: file, line: line) {
        () throws(E) in
        try body(layout)
      }
    }
  }
}

/// Run the closure and check that it did not leak any `LifetimeTracked`
/// instances. A leak is reported at the call site of this function.
func withLifetimeTracking<E: Error, R: ~Copyable>(
  file: String = #file,
  line: UInt = #line,
  _ body: () throws(E) -> R
) throws(E) -> R {
  defer {
    expectEqual(
      LifetimeTracked.instances, 0,
      "Potential leak of \(LifetimeTracked.instances) objects: \(trace)"
    )
  }
  expectEqual(
    LifetimeTracked.instances, 0,
    "Unexpectedly found tracked instances: \(trace)"
  )
  return try body()
}

func trackedArray(layout: ArrayLayout) -> UniqueArray<LifetimeTracked> {
  UniqueArray(capacity: layout.capacity) { span in
    for i in 0 ..< layout.count {
      span.append(LifetimeTracked(i))
    }
  }
}

func values(of array: borrowing UniqueArray<LifetimeTracked>) -> [Int] {
  var result: [Int] = []
  result.reserveCapacity(array.count)
  for i in 0 ..< array.count {
    result.append(array[i].value)
  }
  return result
}

func values(of span: borrowing Span<LifetimeTracked>) -> [Int] {
  var result: [Int] = []
  result.reserveCapacity(span.count)
  for i in 0 ..< span.count {
    result.append(span[i].value)
  }
  return result
}

/// Check that `array` contains the given values, in order, both when read
/// through its subscript and when read through its `span`.
func expectValues(
  _ array: borrowing UniqueArray<LifetimeTracked>,
  _ expected: some Sequence<Int>,
  file: String = #file,
  line: UInt = #line
) {
  let expected = Array(expected)
  expectEqual(
    values(of: array), expected, "subscript: \(trace)", file: file, line: line
  )
  expectEqual(
    values(of: array.span), expected, "span: \(trace)", file: file, line: line
  )
}

func expectSpanValues(
  _ span: borrowing Span<LifetimeTracked>,
  _ expected: some Sequence<Int>,
  file: String = #file,
  line: UInt = #line
) {
  let expected = Array(expected)
  expectEqual(span.count, expected.count, "\(trace)", file: file, line: line)
  expectEqual(values(of: span), expected, "\(trace)", file: file, line: line)
}

struct TestError: Error, Equatable, Hashable {}

// MARK: - Test fixtures

suite.test("trackedArray(layout:)")
.require(.minimumStdlib(.stdlib_6_4)).code {
  withSomeArrayLayouts("layout", ofCapacities: [0, 10, 100]) { layout in
    withLifetimeTracking {
      let a = trackedArray(layout: layout)
      expectEqual(a.capacity, layout.capacity, "\(trace)")
      expectEqual(a.count, layout.count, "\(trace)")
      expectValues(a, 0 ..< layout.count)
      expectEqual(LifetimeTracked.instances, layout.count, "\(trace)")
    }
  }
}

// MARK: - Layout

suite.test("MemoryLayout")
.require(.minimumStdlib(.stdlib_6_4)).code {
  let word = MemoryLayout<Int>.size
  expectEqual(MemoryLayout<UniqueArray<Int>>.stride, 3 * word)
  expectEqual(MemoryLayout<UniqueArray<Int>?>.stride, 3 * word)
}

// MARK: - Basics

suite.test("basics")
.require(.minimumStdlib(.stdlib_6_4)).code {
  withLifetimeTracking {
    var array = UniqueArray<LifetimeTracked>()
    expectTrue(array.isEmpty)
    expectEqual(array.count, 0)
    expectEqual(array.capacity, 0)
    expectEqual(LifetimeTracked.instances, 0)

    array.append(LifetimeTracked(10))
    expectFalse(array.isEmpty)
    expectEqual(array.count, 1)
    expectEqual(array.capacity, 1) // This assumes a specific growth behavior
    expectEqual(array[0].value, 10)
    expectEqual(LifetimeTracked.instances, 1)

    array.append(LifetimeTracked(20))
    expectFalse(array.isEmpty)
    expectEqual(array.count, 2)
    expectEqual(array.capacity, 2) // This assumes a specific growth behavior
    expectEqual(array[0].value, 10)
    expectEqual(array[1].value, 20)
    expectEqual(LifetimeTracked.instances, 2)

    let old = array.remove(at: 0)
    expectEqual(old.value, 10)
    expectFalse(array.isEmpty)
    expectEqual(array.count, 1)
    expectEqual(array.capacity, 2) // This assumes a specific growth behavior
    expectEqual(array[0].value, 20)
    expectEqual(LifetimeTracked.instances, 2)
    _ = consume old
    expectEqual(LifetimeTracked.instances, 1)

    let old2 = array.remove(at: 0)
    expectEqual(old2.value, 20)
    expectEqual(array.count, 0)
    expectEqual(array.capacity, 2) // This assumes a specific growth behavior
    expectTrue(array.isEmpty)
    expectEqual(LifetimeTracked.instances, 1)
    _ = consume old2
    expectEqual(LifetimeTracked.instances, 0)
  }
}

suite.test("index properties")
.require(.minimumStdlib(.stdlib_6_4)).code {
  withSomeArrayLayouts("layout", ofCapacities: [0, 10, 100]) { layout in
    withLifetimeTracking {
      let a = trackedArray(layout: layout)
      expectEqual(a.startIndex, 0, "\(trace)")
      expectEqual(a.endIndex, layout.count, "\(trace)")
      expectEqual(a.indices, 0 ..< layout.count, "\(trace)")
    }
  }
}

// MARK: - Initializers

suite.test("init(minimumCapacity:)")
.require(.minimumStdlib(.stdlib_6_4)).code {
  do {
    let a = UniqueArray<Int>(minimumCapacity: 0)
    expectEqual(a.capacity, 0)
    expectEqual(a.count, 0)
    expectEqual(a.freeCapacity, 0)
    expectTrue(a.isEmpty)
  }

  do {
    let a = UniqueArray<Int>(minimumCapacity: 10)
    expectEqual(a.capacity, 10)
    expectEqual(a.count, 0)
    expectEqual(a.freeCapacity, 10)
    expectTrue(a.isEmpty)
  }
}

suite.test("init(capacity:initializingWith:)")
.require(.minimumStdlib(.stdlib_6_4)).code {
  withSomeArrayLayouts("layout", ofCapacities: [0, 10, 100]) { layout in
    withLifetimeTracking {
      let a = UniqueArray<LifetimeTracked>(capacity: layout.capacity) { span in
        expectEqual(span.capacity, layout.capacity, "\(trace)")
        expectEqual(span.count, 0, "\(trace)")
        for i in 0 ..< layout.count {
          span.append(LifetimeTracked(i))
        }
      }
      expectEqual(a.capacity, layout.capacity, "\(trace)")
      expectEqual(a.count, layout.count, "\(trace)")
      expectEqual(a.freeCapacity, layout.capacity - layout.count, "\(trace)")
      expectEqual(a.isEmpty, layout.count == 0, "\(trace)")
      expectValues(a, 0 ..< layout.count)
    }
  }
}

suite.test("init(repeating:count:)")
.require(.minimumStdlib(.stdlib_6_4)).code {
  withEvery("c", in: [0, 10, 100]) { c in
    withLifetimeTracking {
      let value = LifetimeTracked(0)
      let a = UniqueArray(repeating: value, count: c)
      expectEqual(a.capacity, c, "\(trace)")
      expectEqual(a.count, c, "\(trace)")
      expectEqual(a.freeCapacity, 0, "\(trace)")
      expectEqual(a.isEmpty, c == 0, "\(trace)")
      for i in 0 ..< c {
        expectTrue(a[i] === value, "\(trace)")
      }
    }
  }
}

suite.test("init(capacity:copying:)/Sequence")
.require(.minimumStdlib(.stdlib_6_4)).code {
  withSomeArrayLayouts("layout", ofCapacities: [0, 10, 100]) { layout in
    withLifetimeTracking {
      let a = UniqueArray(
        capacity: layout.capacity,
        copying: (0 ..< layout.count).map { LifetimeTracked($0) })
      expectEqual(LifetimeTracked.instances, layout.count, "\(trace)")
      expectEqual(a.capacity, layout.capacity, "\(trace)")
      expectEqual(a.count, layout.count, "\(trace)")
      expectEqual(a.isEmpty, layout.count == 0, "\(trace)")
      expectValues(a, 0 ..< layout.count)
    }
  }
}

suite.test("init(capacity:copying:)/Span")
.require(.minimumStdlib(.stdlib_6_4)).code {
  withSomeArrayLayouts("layout", ofCapacities: [0, 10, 100]) { layout in
    withLifetimeTracking {
      let a = trackedArray(layout: layout)
      let b = UniqueArray(capacity: layout.capacity, copying: a.span)
      expectEqual(LifetimeTracked.instances, layout.count, "\(trace)")
      expectEqual(b.capacity, layout.capacity, "\(trace)")
      expectEqual(b.count, layout.count, "\(trace)")
      expectEqual(b.freeCapacity, layout.capacity - layout.count, "\(trace)")
      expectEqual(b.isEmpty, layout.count == 0, "\(trace)")
      expectValues(b, 0 ..< layout.count)
    }
  }
}

// MARK: - Spans

suite.test("span")
.require(.minimumStdlib(.stdlib_6_4)).code {
  withSomeArrayLayouts("layout", ofCapacities: [0, 10, 100]) { layout in
    withLifetimeTracking {
      let a = trackedArray(layout: layout)
      expectEqual(values(of: a.span), Array(0 ..< layout.count), "\(trace)")
    }
  }
}

suite.test("mutableSpan")
.require(.minimumStdlib(.stdlib_6_4)).code {
  withSomeArrayLayouts("layout", ofCapacities: [0, 10, 100]) { layout in
    withLifetimeTracking {
      var a = trackedArray(layout: layout)
      var span = a.mutableSpan
      expectEqual(span.count, layout.count, "\(trace)")
      for i in 0 ..< layout.count {
        expectEqual(span[i].value, i, "\(trace)")
        span[i] = LifetimeTracked(-i)
      }
      expectValues(a, (0..<layout.count).map({ $0 * -1 }))
    }
  }
}

// MARK: - Element access

suite.test("swapAt(_:_:)")
.require(.minimumStdlib(.stdlib_6_4)).code {
  withSomeArrayLayouts("layout", ofCapacities: [0, 10, 100]) { layout in
    withLifetimeTracking {
      var a = trackedArray(layout: layout)
      for i in 0 ..< layout.count / 2 {
        a.swapAt(i, layout.count - 1 - i)
      }
      expectValues(a, (0 ..< layout.count).reversed())
      expectEqual(LifetimeTracked.instances, layout.count, "\(trace)")
    }
  }
}

suite.test("edit(_:)")
.require(.minimumStdlib(.stdlib_6_4)).code {
  withSomeArrayLayouts("layout", ofCapacities: [0, 10, 100]) { layout in
    withLifetimeTracking {
      var a = trackedArray(layout: layout)
      a.edit { span in
        expectEqual(span.capacity, layout.capacity, "\(trace)")
        expectEqual(span.count, layout.count, "\(trace)")
        span.removeAll()
        expectEqual(LifetimeTracked.instances, 0, "\(trace)")
      }
      expectEqual(a.count, 0, "\(trace)")

      a.edit { span in
        expectEqual(span.capacity, layout.capacity, "\(trace)")
        expectEqual(span.count, 0, "\(trace)")
        for i in 0 ..< span.capacity {
          span.append(LifetimeTracked(-i))
        }
        expectEqual(LifetimeTracked.instances, layout.capacity, "\(trace)")
      }
      expectEqual(a.count, layout.capacity, "\(trace)")

      do {
        try a.edit { span in
          expectEqual(LifetimeTracked.instances, layout.capacity, "\(trace)")
          while !span.isEmpty {
            if span.count == layout.count { break }
            let old = span.removeLast()
            expectEqual(old.value, -span.count, "\(trace)")
          }
          throw TestError()
        }
        expectationFailure(
          "unexpected success",
          trace: "\(trace)",
          stackTrace: SourceLocStack().withCurrentLoc()
        )
      } catch let error as TestError {
        // this is the expected path
        expectEqual(error, TestError())
      } catch {
        expectationFailure(
          "wrong error thrown: \(error)",
          trace: "\(trace)",
          stackTrace: SourceLocStack().withCurrentLoc()
        )
      }
      expectValues(a, (0 ..< layout.count).map { -$0 })
      expectEqual(LifetimeTracked.instances, layout.count, "\(trace)")
    }
  }
}

// MARK: - Capacity

suite.test("setCapacity(_:)")
.require(.minimumStdlib(.stdlib_6_4)).code {
  withSomeArrayLayouts("layout", ofCapacities: [0, 10, 100]) { layout in
    let newCapacities: Set<Int> = [
      layout.capacity, layout.count, layout.count + 1, layout.capacity + 1,
      0, layout.count - 1
    ]
    withEvery("newCapacity", in: newCapacities.sorted()) { newCapacity in
      withLifetimeTracking {
        var a = trackedArray(layout: layout)
        expectEqual(a.count, layout.count, "\(trace)")
        expectEqual(a.capacity, layout.capacity, "\(trace)")
        a.setCapacity(newCapacity)
        expectEqual(a.count, layout.count, "\(trace)")
        expectEqual(a.capacity, Swift.max(newCapacity, layout.count), "\(trace)")
        expectEqual(LifetimeTracked.instances, layout.count, "\(trace)")
        expectValues(a, 0 ..< layout.count)
      }
    }
  }
}

#if canImport(Darwin)
import Darwin
#endif

/// Returns the number of bytes currently allocated on the heap, or
/// `nil` if the deployment platform doesn't provide that information.
public func _heapBytesInUse() -> Int? {
#if canImport(Darwin)
  var stats = malloc_statistics_t()
  unsafe malloc_zone_statistics(nil, &stats)
  return stats.size_in_use
#else
  return nil
#endif
}

/// Runs the closure, then reports a test failure if the heap grew by
/// the given number of bytes during the closure's execution.
///
/// This is useful for catching leaks of raw allocations (such as storage
/// buffers) that cannot be detected by `LifetimeTracked` cannot detect.
/// To get a reliable signal, `body` should repeat the operation under test
/// many times, so that a leak would grow the heap well beyond `tolerance`.
/// Avoid calling `expect*` functions within `body`, or any other function
/// that allocates memory besides the allocations under investigation.
func expectNoHeapGrowth<E: Error, R: ~Copyable>(
  tolerance: Int,
  _ message: @autoclosure () -> String = "",
  file: String = #file,
  line: UInt = #line,
  _ body: () throws(E) -> R
) throws(E) -> R {
  guard let before = _heapBytesInUse() else { return try body() }
  defer {
    let growth = _heapBytesInUse()! - before
    if growth >= tolerance {
      expectationFailure(
        "Heap grew by \(growth) bytes (tolerance: \(tolerance))",
        trace: message(),
        stackTrace: SourceLocStack().withCurrentLoc(file: file, line: line)
      )
    }
  }
  return try body()
}

suite.test("setCapacity(0) doesn't leak")
.require(.minimumStdlib(.stdlib_6_5))
.skip(.always("run leak checks manually"))
.code {
  // This test is overly expensive for CI, and isn't tuned for ASAN.
  expectNoHeapGrowth(tolerance: 64 * 1024) {
    // Leaking a zero-capacity allocation adds 16 bytes or more per iteration.
    for _ in 0 ..< 10_000 {
      var a = UniqueArray<Int>(capacity: 10)
      a.setCapacity(0)
      expectEqual(a.capacity, 0)
      a.setCapacity(5)
      a.append(1)
      a.removeAll()
      a.setCapacity(0)
      expectEqual(a.capacity, 0)
      _ = consume a
    }
  }
}

suite.test("reserveCapacity(_:)")
.require(.minimumStdlib(.stdlib_6_4)).code {
  withSomeArrayLayouts("layout", ofCapacities: [0, 10, 100]) { layout in
    let newCapacities: Set<Int> = [
      0, layout.count - 1, layout.count, layout.count + 1,
      layout.capacity, layout.capacity + 1
    ]
    withEvery("newCapacity", in: newCapacities.sorted()) { newCapacity in
      withLifetimeTracking {
        var a = trackedArray(layout: layout)
        expectEqual(a.count, layout.count, "\(trace)")
        expectEqual(a.capacity, layout.capacity, "\(trace)")
        a.reserveCapacity(newCapacity)
        expectEqual(a.count, layout.count, "\(trace)")
        expectEqual(
          a.capacity, Swift.max(layout.capacity, newCapacity), "\(trace)"
        )
        expectEqual(LifetimeTracked.instances, layout.count, "\(trace)")
        expectValues(a, 0 ..< layout.count)
      }
    }
  }
}

// MARK: - Removals

suite.test("removeAll()")
.require(.minimumStdlib(.stdlib_6_4)).code {
  withSomeArrayLayouts("layout", ofCapacities: [0, 10, 100]) { layout in
    withLifetimeTracking {
      var a = trackedArray(layout: layout)
      a.removeAll()
      expectTrue(a.isEmpty, "\(trace)")
      expectEqual(a.capacity, layout.capacity, "\(trace)")
      expectEqual(LifetimeTracked.instances, 0, "\(trace)")
    }
  }
}

suite.test("removeLast()")
.require(.minimumStdlib(.stdlib_6_4)).code {
  withSomeArrayLayouts("layout", ofCapacities: [0, 10, 100]) { layout in
    withLifetimeTracking {
      var a = trackedArray(layout: layout)
      for i in 0 ..< layout.count {
        let old = a.removeLast()
        expectEqual(old.value, layout.count - 1 - i, "\(trace)")
        expectEqual(a.count, layout.count - 1 - i, "\(trace)")
        expectEqual(a.capacity, layout.capacity, "\(trace)")
      }
      expectEqual(LifetimeTracked.instances, 0, "\(trace)")
    }
  }
}

suite.test("removeLast(_:)")
.require(.minimumStdlib(.stdlib_6_4)).code {
  withSomeArrayLayouts("layout", ofCapacities: [0, 10, 100]) { layout in
    withEvery("k", in: 0 ..< layout.count) { k in
      withLifetimeTracking {
        var expected = Array(0 ..< layout.count)
        expected.removeLast(k)

        var a = trackedArray(layout: layout)
        expectEqual(LifetimeTracked.instances, layout.count, "\(trace)")
        a.removeLast(k)
        expectEqual(LifetimeTracked.instances, layout.count - k, "\(trace)")
        expectValues(a, expected)
      }
    }
  }
}

suite.test("remove(at:)")
.require(.minimumStdlib(.stdlib_6_4)).code {
  withSomeArrayLayouts("layout", ofCapacities: [0, 10, 100]) { layout in
    withEvery("i", in: 0 ..< layout.count) { i in
      withLifetimeTracking {
        var expected = Array(0 ..< layout.count)
        expected.remove(at: i)

        var a = trackedArray(layout: layout)
        let old = a.remove(at: i)
        expectEqual(old.value, i, "\(trace)")
        expectValues(a, expected)
      }
    }
  }
}

suite.test("removeSubrange(_:)")
.require(.minimumStdlib(.stdlib_6_4)).code {
  withSomeArrayLayouts("layout", ofCapacities: [0, 10, 100]) { layout in
    withEveryRange("range", in: 0 ..< layout.count) { range in
      withLifetimeTracking {
        var expected = Array(0 ..< layout.count)
        expected.removeSubrange(range)

        var a = trackedArray(layout: layout)
        a.removeSubrange(range)
        expectValues(a, expected)
      }
    }
  }
}

suite.test("popLast()")
.require(.minimumStdlib(.stdlib_6_4)).code {
  withSomeArrayLayouts("layout", ofCapacities: [0, 10, 100]) { layout in
    withLifetimeTracking {
      var expected = Array(0 ..< layout.count)
      let expectedItem = expected.popLast()

      var a = trackedArray(layout: layout)
      let item = a.popLast()

      expectEqual(item?.value, expectedItem, "\(trace)")
      expectValues(a, expected)
    }
  }
}

// MARK: - Appending

suite.test("append(_:)/geometric growth")
.require(.minimumStdlib(.stdlib_6_4)).code {
  // This test depends on the precise growth curve of UniqueArray, which is not
  // part of its stable API. The test may need to be updated accordingly.
  withLifetimeTracking {
    var array = UniqueArray<LifetimeTracked>()
    expectEqual(array.capacity, 0)

    array.append(LifetimeTracked(0))
    expectEqual(array.capacity, 1)
    array.append(LifetimeTracked(1))
    expectEqual(array.capacity, 2)
    array.append(LifetimeTracked(2))
    expectEqual(array.capacity, 3)
    array.append(LifetimeTracked(3))
    expectEqual(array.capacity, 5)
    array.append(LifetimeTracked(4))
    expectEqual(array.capacity, 5)
    array.append(LifetimeTracked(5))
    expectEqual(array.capacity, 8)
    array.append(LifetimeTracked(6))
    expectEqual(array.capacity, 8)
    array.append(LifetimeTracked(7))
    expectEqual(array.capacity, 8)
    array.append(LifetimeTracked(8))
    expectEqual(array.capacity, 12)

    for i in 9 ..< 100 {
      array.append(LifetimeTracked(i))
    }
    expectEqual(LifetimeTracked.instances, 100)
    expectEqual(array.count, 100)
    expectEqual(array.capacity, 140)

    do {
      let additions = UniqueArray<LifetimeTracked>(capacity: 300) { span in
        for i in 0 ..< 300 {
          span.append(LifetimeTracked(100 + i))
        }
      }
      array.append(copying: additions.span)
    }
    expectEqual(array.capacity, 400)

    expectEqual(LifetimeTracked.instances, 400)
    for i in 0 ..< 400 {
      expectEqual(array[i].value, i)
    }

    _ = consume array
    expectEqual(LifetimeTracked.instances, 0)
  }
}

suite.test("append(_:)")
.require(.minimumStdlib(.stdlib_6_4)).code {
  withSomeArrayLayouts("layout", ofCapacities: [0, 10, 100]) { layout in
    withLifetimeTracking {
      let c = 2 * layout.capacity + 10
      var a = trackedArray(layout: layout)
      for i in layout.count ..< c {
        a.append(LifetimeTracked(i))
        expectEqual(a.count, i + 1, "\(trace)")
        expectValues(a, 0 ..< i + 1)
      }
      expectEqual(LifetimeTracked.instances, c, "\(trace)")
    }
  }
}

suite.test("append(copying:)/Sequence")
.require(.minimumStdlib(.stdlib_6_4)).code {
  withSomeArrayLayouts("layout", ofCapacities: [0, 10, 100]) { layout in
    withEvery("isContiguous", in: [false, true]) { isContiguous in
      withLifetimeTracking {
        let c = 2 * layout.capacity + 10
        var a = trackedArray(layout: layout)
        if isContiguous {
          let additions = (layout.count ..< c).map { LifetimeTracked($0) }
          a.append(copying: additions)
        } else {
          let additions = MinimalSequence(
            elements: (layout.count ..< c).map { LifetimeTracked($0) },
            underestimatedCount: .half
          )
          a.append(copying: additions)
        }
        expectValues(a, 0 ..< c)
        expectEqual(LifetimeTracked.instances, c, "\(trace)")
      }
    }
  }
}

suite.test("append(copying:)/Span")
.require(.minimumStdlib(.stdlib_6_4)).code {
  withSomeArrayLayouts("layout", ofCapacities: [0, 10, 100]) { layout in
    withEvery("additions", in: [0, 1, 10, 100]) { additions in
      withLifetimeTracking {
        var a = trackedArray(layout: layout)
        var b = ContiguousArray(
          (0 ..< additions).map { LifetimeTracked(layout.count + $0) }
        )
        a.append(copying: b.span)
        b = []
        let c = layout.count + additions
        expectValues(a, 0 ..< c)
        expectEqual(LifetimeTracked.instances, c, "\(trace)")
      }
    }
  }
}

suite.test("append(moving:)/OutputSpan")
.require(.minimumStdlib(.stdlib_6_4)).code {
  withSomeArrayLayouts("layout", ofCapacities: [0, 10, 100]) { layout in
    withEvery("additions", in: [0, 1, 10, 100]) { additions in
      withLifetimeTracking {
        var a = trackedArray(layout: layout)
        var b = UniqueArray<LifetimeTracked>(capacity: additions) { span in
          for i in 0 ..< additions {
            span.append(LifetimeTracked(layout.count + i))
          }
        }
        b.edit { a.append(moving: &$0) }
        let c = layout.count + additions
        expectEqual(b.count, 0, "\(trace)")
        expectValues(a, 0 ..< c)
        expectEqual(LifetimeTracked.instances, c, "\(trace)")
      }
    }
  }
}

// MARK: - Insertions

suite.test("insert(_:at:)")
.require(.minimumStdlib(.stdlib_6_4)).code {
  withSomeArrayLayouts("layout", ofCapacities: [0, 10, 100]) { layout in
    withEvery("i", in: 0 ... layout.count) { i in
      withLifetimeTracking {
        var expected = Array(0 ..< layout.count)
        expected.insert(-1, at: i)

        var a = trackedArray(layout: layout)
        a.insert(LifetimeTracked(-1), at: i)

        expectValues(a, expected)
        expectEqual(LifetimeTracked.instances, layout.count + 1, "\(trace)")
      }
    }
  }
}

suite.test("insert(copying:at:)/Collection")
.require(.minimumStdlib(.stdlib_6_4)).code {
  withSomeArrayLayouts("layout", ofCapacities: [0, 10, 100]) { layout in
    withEvery("c", in: [0, 1, 10, 100]) { c in
      withEvery("i", in: 0 ... layout.count) { i in
        withLifetimeTracking {
          let addition = layout.count ..< layout.count + c

          var expected = Array(0 ..< layout.count)
          expected.insert(contentsOf: addition, at: i)

          var a = trackedArray(layout: layout)
          a.insert(copying: addition.map { LifetimeTracked($0) }, at: i)

          expectValues(a, expected)
          expectEqual(LifetimeTracked.instances, layout.count + c, "\(trace)")
        }
      }
    }
  }
}

suite.test("insert(copying:at:)/Span")
.require(.minimumStdlib(.stdlib_6_4)).code {
  withSomeArrayLayouts("layout", ofCapacities: [0, 10, 100]) { layout in
    withEvery("i", in: 0 ... layout.count) { i in
      withEvery("c", in: [0, 1, 10, 100]) { c in
        withLifetimeTracking {
          let addition = layout.count ..< layout.count + c

          var expected = Array(0 ..< layout.count)
          expected.insert(contentsOf: addition, at: i)

          var a = trackedArray(layout: layout)
          var b = ContiguousArray(addition.map { LifetimeTracked($0) })
          a.insert(copying: b.span, at: i)
          b = []

          expectValues(a, expected)
          expectEqual(LifetimeTracked.instances, layout.count + c, "\(trace)")
        }
      }
    }
  }
}

// MARK: - Replacements

suite.test("replaceSubrange(_:addingCount:initializingWith:)/partial")
.require(.minimumStdlib(.stdlib_6_4)).code {
  let fillTwo: (inout OutputSpan<Int>) -> Void = { span in
    span.append(100)
    span.append(101)
  }

  var a = UniqueArray<Int>()
  a.replaceSubrange(0 ..< 0, addingCount: 5, initializingWith: fillTwo)
  expectEqual(a.count, 2)
  expectEqual(a[0], 100)
  expectEqual(a[1], 101)

  var b = UniqueArray<Int>(capacity: 10)
  b.append(0)
  b.append(1)
  b.append(2)
  b.replaceSubrange(1 ..< 2, addingCount: 5, initializingWith: fillTwo)
  expectEqual(b.count, 4)
  expectEqual(b[0], 0)
  expectEqual(b[1], 100)
  expectEqual(b[2], 101)
  expectEqual(b[3], 2)

  b.insert(addingCount: 5, at: 0, initializingWith: fillTwo)
  expectEqual(b.count, 6)
  expectEqual(b[0], 100)
  expectEqual(b[1], 101)
  expectEqual(b[2], 0)
}

suite.test("replaceSubrange(_:copying:)/Collection")
.require(.minimumStdlib(.stdlib_6_4)).code {
  withSomeArrayLayouts("layout", ofCapacities: [0, 5, 10]) { layout in
    withEveryRange("range", in: 0 ..< layout.count) { range in
      withEvery("c", in: [0, 1, 10, 100]) { c in
        withLifetimeTracking {
          var expected = Array(0 ..< layout.count)
          let addition = (0 ..< c).map { -100 - $0 }
          expected.replaceSubrange(range, with: addition)

          var a = trackedArray(layout: layout)
          a.replaceSubrange(range, copying: addition.map { LifetimeTracked($0) })

          expectValues(a, expected)
          expectEqual(
            LifetimeTracked.instances, layout.count - range.count + c,
            "\(trace)")

          if c <= range.count {
            expectEqual(a.capacity, layout.capacity, "\(trace)")
          }
        }
      }
    }
  }
}

suite.test("replaceSubrange(_:copying:)/Span")
.require(.minimumStdlib(.stdlib_6_4)).code {
  withSomeArrayLayouts("layout", ofCapacities: [0, 5, 10]) { layout in
    withEveryRange("range", in: 0 ..< layout.count) { range in
      withEvery("c", in: [0, 1, 10, 100]) { c in
        withLifetimeTracking {
          var expected = Array(0 ..< layout.count)
          let addition = (0 ..< c).map { -100 - $0 }
          expected.replaceSubrange(range, with: addition)

          var a = trackedArray(layout: layout)
          var b = ContiguousArray(addition.map { LifetimeTracked($0) })
          a.replaceSubrange(range, copying: b.span)
          b = []

          expectValues(a, expected)
          expectEqual(
            LifetimeTracked.instances, layout.count - range.count + c,
            "\(trace)")

          if c <= range.count {
            expectEqual(a.capacity, layout.capacity, "\(trace)")
          }
        }
      }
    }
  }
}

suite.test("replaceSubrange(_:copying:)/UnsafeBufferPointer")
.require(.minimumStdlib(.stdlib_6_4)).code {
  withSomeArrayLayouts("layout", ofCapacities: [0, 5, 10]) { layout in
    withEveryRange("range", in: 0 ..< layout.count) { range in
      withEvery("c", in: [0, 1, 10, 100]) { c in
        withLifetimeTracking {
          var expected = Array(0 ..< layout.count)
          let addition = (0 ..< c).map { -100 - $0 }
          expected.replaceSubrange(range, with: addition)

          var a = trackedArray(layout: layout)
          var b = addition.map { LifetimeTracked($0) }
          b.withUnsafeBufferPointer { buffer in
            unsafe a.replaceSubrange(range, copying: buffer)
          }
          b = []

          expectValues(a, expected)
          expectEqual(
            LifetimeTracked.instances, layout.count - range.count + c,
            "\(trace)")

          if c <= range.count {
            expectEqual(a.capacity, layout.capacity, "\(trace)")
          }
        }
      }
    }
  }
}
