// RUN: %target-run-simple-swift(-enable-experimental-feature Embedded -Onone -parse-as-library -wmo %target-embedded-posix-shim) | %FileCheck %s
// RUN: %target-run-simple-swift(-enable-experimental-feature Embedded -O -parse-as-library -wmo %target-embedded-posix-shim) | %FileCheck %s

// REQUIRES: executable_test
// REQUIRES: swift_feature_Embedded

// Fails in OV due to the tuplePackElements function.
// XFAIL: swift_test_mode_optimize_none_with_opaque_values


public func printPackElements<each T: BinaryInteger>(s: repeat each T) {
  for elem in repeat each s {
    printInt(elem)
  }
}

public struct S<each T: BinaryInteger> {
  let vals: (repeat each T)
}

@inline(never)
public func make() -> S<Int, Int8, Int> {
  return S(vals: (Int(1), Int8(2), Int(3)))
}

@inline(never)
func printInt<T: BinaryInteger>(_ n: T) {
  print(n)
}

public func printTupleElements<each T: BinaryInteger>(s: S<repeat each T>) {
  for elem in repeat each s.vals {
    print(elem)
  }
}

public func nestedPackElements<each T: BinaryInteger, each U: BinaryInteger>(ts: repeat each T, us: repeat each U) {
  for t in repeat each ts {
    for u in repeat each us {
      print("\(t) \(u)")
    }
  }
}

// The loop body calls a protocol requirement directly on the pack element.
public func printBitWidths<each T: BinaryInteger>(s: repeat each T) {
  for elem in repeat each s {
    print(elem.bitWidth)
  }
}

public func sequentialPackLoops<each T: BinaryInteger>(s: repeat each T) {
  for elem in repeat each s {
    print(elem)
  }
  for elem in repeat each s {
    print(elem * 10)
  }
}

public func packLoopInWhileLoop<each T: BinaryInteger>(n: Int, s: repeat each T) {
  var i = 0
  while i < n {
    for elem in repeat each s {
      print("\(i) \(elem)")
    }
    i += 1
  }
}

public func siblingNestedPackLoops<each T: BinaryInteger, each U: BinaryInteger>(ts: repeat each T, us: repeat each U) {
  for t in repeat each ts {
    for u in repeat each us {
      print("\(t) \(u)")
    }
  }
  for u in repeat each us {
    for t in repeat each ts {
      print("\(u) \(t)")
    }
  }
}

public func zippedPackElements<each T: BinaryInteger, each U: BinaryInteger>(ts: repeat each T, us: repeat each U)
    where (repeat (each T, each U)): Any {
  for (t, u) in repeat (each ts, each us) {
    print("\(t) \(u)")
  }
}

public func tuplePackElements<each T: BinaryInteger>(ts: (repeat each T)) {
  (repeat print(each ts))
}

// Pack loops with early exits and other control flow in the body.
public func breakFromPackLoop<each T: BinaryInteger>(s: repeat each T) {
  for elem in repeat each s {
    if elem.bitWidth == 16 { break }
    print(elem)
  }
}

public func returnFromPackLoop<each T: BinaryInteger>(s: repeat each T) -> Int {
  for elem in repeat each s {
    if elem.bitWidth == 16 { return 1 }
    print(elem)
  }
  return 0
}

public func continueInPackLoop<each T: BinaryInteger>(s: repeat each T) {
  for elem in repeat each s {
    if elem.bitWidth == 16 { continue }
    print(elem)
  }
}

public func ifInPackLoop<each T: BinaryInteger>(s: repeat each T) {
  for elem in repeat each s {
    if elem.bitWidth == 16 { print("sixteen") }
    print(elem)
  }
}

enum PackError: Error {
  case sixteenBits
}

@inline(never)
func throwIfSixteenBits<T: BinaryInteger>(_ n: T) throws {
  print("checking \(n)")
  if n.bitWidth == 16 { throw PackError.sixteenBits }
}

public func throwFromPackLoop<each T: BinaryInteger>(s: repeat each T) throws {
  for elem in repeat each s {
    try throwIfSixteenBits(elem)
    print(elem)
  }
}

public func throwInPackExpansion<each T: BinaryInteger>(s: repeat each T) throws {
  _ = (repeat printInt(each s))
  _ = try (repeat throwIfSixteenBits(each s))
}

// rdar://194622786: Wrapping each optional element in an existential projects
// the payload address of an in-loop stack allocation, and uses it after the
// switch on the element.
public func optionalPackElementsToExistentials<each T: BinaryInteger>(s: repeat (each T)?) {
  var arr: [(any BinaryInteger)?] = []
  repeat arr.append(each s)
  for elem in arr {
    if let elem { print(elem.description) } else { print("nil") }
  }
}

// Issue #89581
struct Values<each Value> {
  var values: (repeat each Value)
}

final class Wrapper<T> {
  var inner: T
  init(_ value: T) {
    inner = value
  }
  func getInner() -> T {
    inner
  }
}

struct WrappedValues<each Value> {
  var values: (repeat Wrapper<each Value>)
  init(_ param: repeat each Value) {
    values = (repeat Wrapper(each param))
  }
}


@main
struct Main {
  static func main() {
    // Homogeneous pack: the pack loop does not need to be unrolled.
    // CHECK: 1
    // CHECK: 2
    // CHECK: 3
    printPackElements(s: 1, 2, 3)

    // Non-homogeneous pack: the pack loop must be unrolled, even at -Onone.
    // CHECK: 1
    // CHECK: 2
    // CHECK: 3
    printPackElements(s: Int8(1), Int16(2), UInt32(3))

    // Empty pack: the body of the pack loop is unreachable.
    // CHECK: before empty pack
    // CHECK-NEXT: after empty pack
    print("before empty pack")
    printPackElements()
    print("after empty pack")

    // rdar://189863699: Embedded Swift: specialized pack-expansion tuple initializer crashes at -Onone
    let s = make()
    // CHECK: 2
    print(s.vals.1)

    // CHECK: 1
    // CHECK: 2
    // CHECK: 3
    printTupleElements(s: s)

    // CHECK: 1 4
    // CHECK: 1 5
    // CHECK: 1 6
    // CHECK: 2 4
    // CHECK: 2 5
    // CHECK: 2 6
    // CHECK: 3 4
    // CHECK: 3 5
    // CHECK: 3 6
    nestedPackElements(ts: Int8(1), Int16(2), UInt32(3), us: Int32(4), UInt16(5), UInt8(6))

    // CHECK: 8
    // CHECK-NEXT: 16
    // CHECK-NEXT: 32
    printBitWidths(s: Int8(1), Int16(2), UInt32(3))

    // CHECK: 1
    // CHECK-NEXT: 2
    // CHECK-NEXT: 10
    // CHECK-NEXT: 20
    sequentialPackLoops(s: Int8(1), Int16(2))

    // CHECK: 0 1
    // CHECK-NEXT: 0 2
    // CHECK-NEXT: 1 1
    // CHECK-NEXT: 1 2
    packLoopInWhileLoop(n: 2, s: Int8(1), Int16(2))

    // CHECK: 1 3
    // CHECK-NEXT: 1 4
    // CHECK-NEXT: 2 3
    // CHECK-NEXT: 2 4
    // CHECK-NEXT: 3 1
    // CHECK-NEXT: 3 2
    // CHECK-NEXT: 4 1
    // CHECK-NEXT: 4 2
    siblingNestedPackLoops(ts: Int8(1), Int16(2), us: Int32(3), UInt8(4))

    // CHECK: 1 3
    // CHECK-NEXT: 2 4
    zippedPackElements(ts: Int8(1), Int16(2), us: Int32(3), UInt8(4))

    // Pack expansion over tuple elements: this uses `tuple_pack_element_addr`,
    // which must be eliminated in Embedded Swift, which is only possible if the
    // pack loop is unrolled.
    // CHECK: 1
    // CHECK-NEXT: 2
    // CHECK-NEXT: 3
    tuplePackElements(ts: (Int8(1), Int16(2), Int32(3)))

    // CHECK: 1
    // CHECK-NEXT: after break
    breakFromPackLoop(s: Int8(1), Int16(2), Int32(3))
    print("after break")

    // CHECK: 7
    // CHECK-NEXT: 1
    print(returnFromPackLoop(s: Int8(7), Int16(8), Int32(9)))

    // CHECK: 1
    // CHECK-NEXT: 3
    continueInPackLoop(s: Int8(1), Int16(2), Int32(3))

    // CHECK: 1
    // CHECK-NEXT: sixteen
    // CHECK-NEXT: 2
    // CHECK-NEXT: 3
    ifInPackLoop(s: Int8(1), Int16(2), Int32(3))

    // CHECK: checking 1
    // CHECK-NEXT: 1
    // CHECK-NEXT: checking 2
    // CHECK-NEXT: caught
    do {
      try throwFromPackLoop(s: Int8(1), Int16(2), Int32(3))
    } catch {
      print("caught")
    }

    // CHECK: checking 1
    // CHECK-NEXT: 1
    // CHECK-NEXT: checking 3
    // CHECK-NEXT: 3
    // CHECK-NEXT: no error
    do {
      try throwFromPackLoop(s: Int8(1), Int32(3))
      print("no error")
    } catch {
      print("caught")
    }

    // CHECK: 1
    // CHECK-NEXT: 2
    // CHECK-NEXT: 3
    // CHECK-NEXT: checking 1
    // CHECK-NEXT: checking 2
    // CHECK-NEXT: caught
    do {
      try throwInPackExpansion(s: Int8(1), Int16(2), Int32(3))
    } catch {
      print("caught")
    }

    let values = Values(values: (true, "Hello!", 0))
    // CHECK: true
    // CHECK-NEXT: Hello!
    // CHECK-NEXT: 0
    print(values.values.0)
    print(values.values.1)
    print(values.values.2)

    let wrappedValues = WrappedValues(true, "Hello!", 0)
    // CHECK: true
    // CHECK-NEXT: Hello!
    // CHECK-NEXT: 0
    print(wrappedValues.values.0.getInner())
    print(wrappedValues.values.1.getInner())
    print(wrappedValues.values.2.getInner())

    // CHECK: 1
    // CHECK-NEXT: nil
    // CHECK-NEXT: 3
    optionalPackElementsToExistentials(s: UInt64(1), Int?.none, Int8(3))
  }
}
