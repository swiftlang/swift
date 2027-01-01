// RUN: %target-run-simple-swift(-enable-experimental-feature CollectionLiteralsWithOwnership) | %FileCheck %s
// RUN: %target-run-simple-swift(-enable-experimental-feature CollectionLiteralsWithOwnership -O -Xfrontend -sil-verify-all) | %FileCheck %s
// RUN: %target-swift-frontend -dump-ast -enable-experimental-feature CollectionLiteralsWithOwnership %s | %FileCheck %s --check-prefix=AST

// REQUIRES: executable_test
// REQUIRES: swift_feature_CollectionLiteralsWithOwnership
// UNSUPPORTED: use_os_stdlib
// UNSUPPORTED: back_deployment_runtime

// SetAlgebra and SIMD refine ExpressibleByConsumingArrayLiteral, so types that
// conform to them use its initializer for array literals without declaring the
// conformance. A type whose array literal elements aren't its elements uses a
// default that calls its init(arrayLiteral:).

struct Flags: OptionSet {
  let rawValue: Int
  static let a = Flags(rawValue: 1)
  static let b = Flags(rawValue: 2)
  static let c = Flags(rawValue: 4)
}

// AST-LABEL: func_decl{{.*}}"flags(_:)"
// AST: array_expr{{.*}}initializer="Swift.(file).SetAlgebra extension.init(arrayLiteralCapacity:initializingByAppendingWith:)
@inline(never)
func flags(_ x: Flags) -> Flags { [x, .c] }

// A set algebra whose array literal elements are strings, but whose elements
// are integers.
struct Lengths: SetAlgebra {
  var storage: Set<Int> = []
  init() {}
  init(arrayLiteral elements: String...) {
    print("Lengths.init(arrayLiteral:)")
    storage = Set(elements.map(\.count))
  }
  func contains(_ member: Int) -> Bool { storage.contains(member) }
  func union(_ other: Lengths) -> Lengths { var r = self; r.formUnion(other); return r }
  func intersection(_ other: Lengths) -> Lengths { var r = self; r.formIntersection(other); return r }
  func symmetricDifference(_ other: Lengths) -> Lengths { var r = self; r.formSymmetricDifference(other); return r }
  @discardableResult
  mutating func insert(_ e: Int) -> (inserted: Bool, memberAfterInsert: Int) { storage.insert(e) }
  mutating func remove(_ e: Int) -> Int? { storage.remove(e) }
  mutating func update(with e: Int) -> Int? { storage.update(with: e) }
  mutating func formUnion(_ other: Lengths) { storage.formUnion(other.storage) }
  mutating func formIntersection(_ other: Lengths) { storage.formIntersection(other.storage) }
  mutating func formSymmetricDifference(_ other: Lengths) { storage.formSymmetricDifference(other.storage) }
}

// AST-LABEL: func_decl{{.*}}"lengths()"
// AST: array_expr{{.*}}initializer="Swift.(file).ExpressibleByConsumingArrayLiteral extension.init(arrayLiteralCapacity:initializingByAppendingWith:)
@available(SwiftStdlib 6.6, *)
@inline(never)
func lengths() -> Lengths { ["a", "bbb", "cc"] }

// AST-LABEL: func_decl{{.*}}"vector()"
// AST: array_expr{{.*}}initializer="Swift.(file).SIMD extension.init(arrayLiteralCapacity:initializingByAppendingWith:)
@inline(never)
func vector() -> SIMD4<Float> { [1, 2, 3, 4] }

@available(SwiftStdlib 6.6, *)
func viaConsuming<T: ExpressibleByConsumingArrayLiteral>(
  _: T.Type, _ a: T.ArrayLiteralElement, _ b: T.ArrayLiteralElement
) -> T where T.ArrayLiteralElement: Copyable {
  T(arrayLiteralCapacity: 2) { append in append(a); append(b) }
}

// CHECK: flags: 5
print("flags:", flags(.a).rawValue)

// CHECK-NEXT: SIMD4<Float>(1.0, 2.0, 3.0, 4.0)
print(vector())

if #available(SwiftStdlib 6.6, *) {
  // CHECK-NEXT: Lengths.init(arrayLiteral:)
  // CHECK-NEXT: lengths: [1, 2, 3]
  print("lengths:", lengths().storage.sorted())

  // CHECK-NEXT: generic flags: 3
  print("generic flags:", viaConsuming(Flags.self, .a, .b).rawValue)

  // CHECK-NEXT: Lengths.init(arrayLiteral:)
  // CHECK-NEXT: generic lengths: [1, 4]
  print("generic lengths:",
        viaConsuming(Lengths.self, "x", "yyyy").storage.sorted())
}
