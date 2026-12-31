// RUN: %target-run-simple-swift(-enable-experimental-feature CollectionLiteralsWithOwnership) | %FileCheck %s
// RUN: %target-run-simple-swift(-enable-experimental-feature CollectionLiteralsWithOwnership -O -Xfrontend -sil-verify-all) | %FileCheck %s
// RUN: %target-swift-frontend -dump-ast -enable-experimental-feature CollectionLiteralsWithOwnership %s | %FileCheck %s --check-prefix=AST

// REQUIRES: executable_test
// REQUIRES: swift_feature_CollectionLiteralsWithOwnership
// UNSUPPORTED: use_os_stdlib
// UNSUPPORTED: back_deployment_runtime

// InlineArray conforms to ExpressibleByConsumingArrayLiteral, so generic code
// can create inline arrays from array literals, including ones with
// noncopyable elements. InlineArray's own array literals don't use the
// conformance.

final class Tracked {
  let tag: String
  init(_ tag: String) { self.tag = tag }
  deinit { print("Tracked(\(tag)) deinit") }
}

struct NC: ~Copyable {
  let value: Int
  deinit { print("NC(\(value)) deinit") }
}

struct MyErr: Error {}

func make(_ tag: String, failing: Bool = false) throws(MyErr) -> Tracked {
  print("evaluating \(tag)")
  if failing { throw MyErr() }
  return Tracked(tag)
}

@available(SwiftStdlib 6.6, *)
func pair<T: ExpressibleByConsumingArrayLiteral & ~Copyable>(
  _: T.Type, _ a: consuming T.ArrayLiteralElement,
  _ b: consuming T.ArrayLiteralElement
) -> T {
  T(arrayLiteralCapacity: 2) { append in append(a); append(b) }
}

@available(SwiftStdlib 6.6, *)
func failingTriple<T: ExpressibleByConsumingArrayLiteral & ~Copyable>(
  _: T.Type
) throws(MyErr) -> T where T.ArrayLiteralElement == Tracked {
  try T(arrayLiteralCapacity: 3) { (append) throws(MyErr) in
    append(try make("a"))
    append(try make("b"))
    append(try make("c", failing: true))
  }
}

// AST-LABEL: func_decl{{.*}}"literal()"
// AST: array_expr
// AST-NOT: initializer=
// AST-SAME: type="InlineArray<3, Int>"
@available(SwiftStdlib 6.2, *)
func literal() -> InlineArray<3, Int> { [1, 2, 3] }

if #available(SwiftStdlib 6.6, *) {
  // CHECK: literal: 1 2 3
  let l = literal()
  print("literal:", l[0], l[1], l[2])

  // CHECK-NEXT: ints: 2 10 20
  let ints = pair(InlineArray<2, Int>.self, 10, 20)
  print("ints:", ints.count, ints[0], ints[1])

  // CHECK-NEXT: noncopyable: 1 2
  // CHECK-NEXT: NC(1) deinit
  // CHECK-NEXT: NC(2) deinit
  do {
    let ncs = pair(InlineArray<2, NC>.self, NC(value: 1), NC(value: 2))
    print("noncopyable:", ncs[0].value, ncs[1].value)
  }

  // An error partway through destroys the elements appended so far.
  // CHECK-NEXT: evaluating a
  // CHECK-NEXT: evaluating b
  // CHECK-NEXT: evaluating c
  // CHECK-DAG: Tracked(a) deinit
  // CHECK-DAG: Tracked(b) deinit
  // CHECK: caught MyErr
  do throws(MyErr) {
    let t = try failingTriple(InlineArray<3, Tracked>.self)
    print("unexpected", t.count)
  } catch {
    print("caught MyErr")
  }
}
