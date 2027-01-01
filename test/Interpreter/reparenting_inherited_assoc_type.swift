// RUN: %target-run-simple-swift(-enable-experimental-feature Reparenting) | %FileCheck %s
// RUN: %target-run-simple-swift(-enable-experimental-feature Reparenting -O -Xfrontend -sil-verify-all) | %FileCheck %s

// REQUIRES: executable_test
// REQUIRES: swift_feature_Reparenting

// A reparented protocol that inherits an associated type with the same name as
// one of its new parent's, from a protocol it already inherited, uses it as the
// witness. Protocol extension members that only apply to some conforming types
// take precedence over the reparented conformance's defaults for those types.

@reparentable
public protocol AnyLiteral: ~Copyable {
  associatedtype ArrayLiteralElement: ~Copyable
}

@reparentable
public protocol Consuming: AnyLiteral, ~Copyable {
  @_nonoverride associatedtype ArrayLiteralElement: ~Copyable
  init(count: Int, append: ((consuming Self.ArrayLiteralElement) -> Void) -> Void)
}

public protocol OldLiteral: AnyLiteral, ~Copyable {
  @_nonoverride associatedtype ArrayLiteralElement: Copyable
  init(arrayLiteral: ArrayLiteralElement...)
}
extension OldLiteral: @reparented AnyLiteral where Self: ~Copyable {}

// Algebra inherits ArrayLiteralElement from OldLiteral, rather than declaring
// its own.
public protocol Algebra: OldLiteral, Consuming {
  associatedtype Element
  init()
  mutating func insert(_ e: Element)
}

extension Algebra: @reparented Consuming {}

// The default for every type that conforms to Algebra.
extension Consuming where Self: Algebra {
  public init(count: Int, append: ((consuming ArrayLiteralElement) -> Void) -> Void) {
    print("general default")
    var elements: [ArrayLiteralElement] = []
    append { elements.append($0) }
    let make: (ArrayLiteralElement...) -> Self = Self.init(arrayLiteral:)
    self = unsafeBitCast(make, to: (([ArrayLiteralElement]) -> Self).self)(elements)
  }
}

// A more-constrained default.
extension Algebra where Element == ArrayLiteralElement {
  public init(count: Int, append: ((consuming ArrayLiteralElement) -> Void) -> Void) {
    print("constrained default")
    self.init()
    append { insert($0) }
  }

  public init(arrayLiteral: Element...) {
    self.init()
    for e in arrayLiteral { insert(e) }
  }
}

struct Bits: Algebra {
  var raw = 0
  init() {}
  mutating func insert(_ e: Int) { raw |= e }
}

// The array literal elements aren't the elements, so only the general default
// applies.
struct Strings: Algebra {
  typealias Element = Int
  var items: [String] = []
  init() {}
  init(arrayLiteral: String...) { items = arrayLiteral }
  mutating func insert(_ e: Int) {}
}

func viaConsuming<T: Consuming>(
  _: T.Type, _ a: T.ArrayLiteralElement, _ b: T.ArrayLiteralElement
) -> T where T.ArrayLiteralElement: Copyable {
  T(count: 2) { append in append(a); append(b) }
}

func elementName<T: AnyLiteral & ~Copyable>(_: T.Type) -> String {
  "\(T.ArrayLiteralElement.self)"
}

// CHECK: constrained default
// CHECK-NEXT: bits: 5
print("bits:", viaConsuming(Bits.self, 1, 4).raw)

// CHECK-NEXT: general default
// CHECK-NEXT: strings: ["x", "y"]
print("strings:", viaConsuming(Strings.self, "x", "y").items)

// CHECK-NEXT: elements: Int String
print("elements:", elementName(Bits.self), elementName(Strings.self))
