// RUN: %target-run-simple-swift(-enable-experimental-feature CollectionLiteralsWithOwnership -parse-as-library) | %FileCheck %s
// RUN: %target-run-simple-swift(-enable-experimental-feature CollectionLiteralsWithOwnership -parse-as-library -O -Xfrontend -sil-verify-all) | %FileCheck %s

// REQUIRES: executable_test
// REQUIRES: concurrency
// REQUIRES: swift_feature_CollectionLiteralsWithOwnership
// UNSUPPORTED: use_os_stdlib
// UNSUPPORTED: back_deployment_runtime

// Array literals of types that conform to ExpressibleByConsumingArrayLiteral
// pass the elements, one at a time, to the 'append' function given to the
// initializer's exactly-once closure, which evaluates the elements in order.

struct NC: ~Copyable {
  let tag: String
  init(_ tag: String) { self.tag = tag }
  deinit { print("NC(\(tag)) deinit") }
}

struct MyErr: Error {}

final class Tracked {
  let tag: String
  init(_ tag: String) { self.tag = tag }
  deinit { print("Tracked(\(tag)) deinit") }
}

func make(_ tag: String, failing: Bool = false) throws(MyErr) -> Tracked {
  print("evaluating \(tag)")
  if failing { throw MyErr() }
  return Tracked(tag)
}

func untypedMake(_ n: Int) throws -> Int { n }
func asyncInt(_ n: Int) async -> Int { n }

@available(SwiftStdlib 6.6, *)
func ints() {
  let a: UniqueArray<Int> = [1, 2, 3]
  print("ints:", a.count, a[0], a[1], a[2])
}

// The exactly-once closure can consume noncopyable values that it captures.
@available(SwiftStdlib 6.6, *)
func noncopyableLocals() {
  let x = NC("let x")
  var y = NC("var y")
  y = NC("var y2")
  let a: UniqueArray<NC> = [x, y, NC("temp")]
  print("noncopyable:", a.count, a[0].tag, a[1].tag, a[2].tag)
}

// An error thrown partway through stops evaluating the elements, and the
// elements that were already appended are destroyed exactly once.
@available(SwiftStdlib 6.6, *)
func throwingPartway() {
  do throws(MyErr) {
    let a: UniqueArray<Tracked> =
      [try make("first"), try make("second"), try make("third", failing: true),
       try make("never")]
    print("unexpected", a.count)
  } catch {
    print("caught MyErr")
  }
}

@available(SwiftStdlib 6.6, *)
func throwingUntyped() throws -> Int {
  let a: UniqueArray<Int> = [try untypedMake(1), 2]
  return a.count
}

@available(SwiftStdlib 6.6, *)
func closureInElement() {
  let base = 10
  let a: UniqueArray<Int> = [{ base + 1 }(), { base + 2 }()]
  print("closures:", a[0], a[1])
}

@available(SwiftStdlib 6.6, *)
func generic<T: ExpressibleByConsumingArrayLiteral & ~Copyable>(
  _: T.Type
) -> T where T.ArrayLiteralElement == Int {
  [7, 8, 9]
}

struct Keyed: Hashable {
  let key: Int
  let tag: String
  static func == (lhs: Keyed, rhs: Keyed) -> Bool { lhs.key == rhs.key }
  func hash(into hasher: inout Hasher) { hasher.combine(key) }
}

@available(SwiftStdlib 6.6, *)
func setLiteral() {
  let s: Set<Int> = [1, 2, 2, 3]
  print("set:", s.count)

  // Only the first occurrence of a duplicate element is kept.
  let keyed: Set<Keyed> =
    [Keyed(key: 1, tag: "first"), Keyed(key: 1, tag: "second")]
  print("keyed set:", keyed.count, keyed.first!.tag)

  let empty: Set<Int> = []
  print("empty set:", empty.count)
}

// SIMD vectors store each element directly, without an intermediate array.
@available(SwiftStdlib 6.6, *)
func simdLiterals() {
  let v: SIMD4<Float> = [1, 2, 3, 4]
  print(v)
  let m: SIMDMask<SIMD4<Int32>> = [true, false, true, false]
  print(m)
}

func floatValue(_ n: Float, failing: Bool = false) throws(MyErr) -> Float {
  if failing { throw MyErr() }
  return n
}

@available(SwiftStdlib 6.6, *)
func simdThrowing() {
  do throws(MyErr) {
    let t: SIMD4<Float> = [try floatValue(5), 6, try floatValue(7), 8]
    print(t)
    let u: SIMD4<Float> =
      [try floatValue(9), try floatValue(0, failing: true), 0, 0]
    print("unexpected", u)
  } catch {
    print("caught MyErr in SIMD literal")
  }
}

// An 'async' element can't be evaluated in the exactly-once closure, so this
// uses Set's ExpressibleByArrayLiteral initializer instead.
@available(SwiftStdlib 6.6, *)
func asyncFallback() async {
  let s: Set<Int> = [await asyncInt(1), 2]
  print("async set:", s.count)
}

@main
struct Main {
  static func main() async throws {
    guard #available(SwiftStdlib 6.6, *) else {
      fatalError("requires the Swift 6.6 standard library")
    }

    // CHECK: ints: 3 1 2 3
    ints()

    // CHECK-NEXT: NC(var y) deinit
    // CHECK-NEXT: noncopyable: 3 let x var y2 temp
    // CHECK-NEXT: NC(let x) deinit
    // CHECK-NEXT: NC(var y2) deinit
    // CHECK-NEXT: NC(temp) deinit
    noncopyableLocals()

    // CHECK-NEXT: evaluating first
    // CHECK-NEXT: evaluating second
    // CHECK-NEXT: evaluating third
    // CHECK-NEXT: Tracked(first) deinit
    // CHECK-NEXT: Tracked(second) deinit
    // CHECK-NEXT: caught MyErr
    throwingPartway()

    // CHECK-NEXT: untyped: 2
    print("untyped:", try throwingUntyped())

    // CHECK-NEXT: closures: 11 12
    closureInElement()

    // CHECK-NEXT: generic: 3
    print("generic:", generic(UniqueArray<Int>.self).count)

    // CHECK-NEXT: set: 3
    // CHECK-NEXT: keyed set: 1 first
    // CHECK-NEXT: empty set: 0
    setLiteral()

    // CHECK-NEXT: async set: 2
    await asyncFallback()

    // CHECK-NEXT: SIMD4<Float>(1.0, 2.0, 3.0, 4.0)
    // CHECK-NEXT: SIMDMask<SIMD4<Int32>>(true, false, true, false)
    simdLiterals()

    // CHECK-NEXT: SIMD4<Float>(5.0, 6.0, 7.0, 8.0)
    // CHECK-NEXT: caught MyErr in SIMD literal
    simdThrowing()
  }
}
