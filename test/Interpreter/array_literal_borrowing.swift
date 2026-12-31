// RUN: %target-run-simple-swift(-enable-experimental-feature CollectionLiteralsWithOwnership) | %FileCheck %s
// RUN: %target-run-simple-swift(-enable-experimental-feature CollectionLiteralsWithOwnership -O -Xfrontend -sil-verify-all) | %FileCheck %s

// REQUIRES: executable_test
// REQUIRES: swift_feature_CollectionLiteralsWithOwnership
// UNSUPPORTED: use_os_stdlib
// UNSUPPORTED: back_deployment_runtime

// With opaque values, nothing extends the storage's lifetime to cover the
// span's uses.
// XFAIL: swift_test_mode_optimize_none_with_opaque_values

// Array literals of types that conform to ExpressibleByBorrowingArrayLiteral
// store their elements contiguously and pass a span of them to the
// initializer. The storage doesn't depend on InlineArray, so this works with
// the default deployment target, which predates InlineArray.

final class Tracked {
  let tag: String
  init(_ tag: String) { self.tag = tag }
  deinit { print("Tracked(\(tag)) deinit") }
}

struct NC: ~Copyable {
  let value: Int
}

struct MyErr: Error {}

func make(_ tag: String, failing: Bool = false) throws(MyErr) -> Tracked {
  print("evaluating \(tag)")
  if failing { throw MyErr() }
  return Tracked(tag)
}

func sum(_ span: Span<Int>) -> Int {
  var result = 0
  for i in span.indices { result += span[i] }
  return result
}

func genericFirst<T>(_ a: T, _ b: T) -> T {
  let span: Span<T> = [a, b]
  return span[0]
}

// Spans can't outlive their storage, so form them in a function rather than
// as global variables.
func test() {
  // CHECK: ints: 3 6
  let ints: Span<Int> = [1, 2, 3]
  print("ints:", ints.count, sum(ints))

  // CHECK-NEXT: empty: 0
  let empty: Span<Int> = []
  print("empty:", empty.count)

  // CHECK-NEXT: single: 1 42
  let single: Span<Int> = [42]
  print("single:", single.count, single[0])

  // The storage outlives the statement that forms the span.
  // CHECK-NEXT: strings: hello world
  do {
    let strings: Span<String> = ["hello", "world"]
    print("strings:", strings[0], strings[1])
  }

  // CHECK-NEXT: bytes: 3 2
  let bytes: RawSpan = [1, 2, 3]
  print("bytes:", bytes.byteCount, bytes.unsafeLoad(fromByteOffset: 1, as: UInt8.self))

  // CHECK-NEXT: noncopyable: 2 7
  do {
    let ncs: Span<NC> = [NC(value: 5), NC(value: 7)]
    print("noncopyable:", ncs.count, ncs[1].value)
  }

  // CHECK-NEXT: generic: first
  print("generic:", genericFirst("first", "second"))

  // The elements are destroyed exactly once, in either order, after the last
  // use of the span.
  // CHECK-NEXT: evaluating a
  // CHECK-NEXT: evaluating b
  // CHECK-NEXT: tracked: a b
  // CHECK-DAG: Tracked(a) deinit
  // CHECK-DAG: Tracked(b) deinit
  // CHECK-NOT: Tracked({{a|b}}) deinit
  do throws(MyErr) {
    let tracked: Span<Tracked> = [try make("a"), try make("b")]
    print("tracked:", tracked[0].tag, tracked[1].tag)
  } catch {
    print("unexpected")
  }

  // An error partway through destroys the elements initialized so far.
  // CHECK: evaluating c
  // CHECK-NEXT: evaluating d
  // CHECK-NEXT: Tracked(c) deinit
  // CHECK-NEXT: caught MyErr
  do throws(MyErr) {
    let tracked: Span<Tracked> =
      [try make("c"), try make("d", failing: true), try make("never")]
    print("unexpected", tracked.count)
  } catch {
    print("caught MyErr")
  }
}

test()
