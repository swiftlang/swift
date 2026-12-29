// RUN: %target-typecheck-verify-swift -enable-experimental-feature CollectionLiteralsWithOwnership
// REQUIRES: swift_feature_CollectionLiteralsWithOwnership

protocol Cloneable: ~Copyable {
  func clone() -> Self
}

extension Int: Cloneable {
  func clone() -> Self { self }
}

extension Double: Cloneable {
  func clone() -> Self { self }
}

// A non-copyable array that can be created with an array literal of cloneable
// elements.
@available(SwiftStdlib 6.6, *)
struct MyArray<Element: ~Copyable>: ~Copyable {
  var storage: UniqueArray<Element>  
}

// expected-note@+2{{requirement from conditional conformance of 'MyArray<Float>' to 'ExpressibleByAnyArrayLiteral'}}
@available(SwiftStdlib 6.6, *)
extension MyArray: ExpressibleByBorrowingArrayLiteral where Element: ~Copyable & Cloneable {
  init(arrayLiteralElements elements: Span<Element>) {
    self.storage = UniqueArray(capacity: elements.count) { outputSpan in
      for element in elements {
        outputSpan.append(element.clone())
      }
    }
  }
}

@available(SwiftStdlib 6.6, *)
func acceptMyArray<T: ~Copyable>(_ collection: consuming MyArray<T>) { }

struct NCInt: ~Copyable, Cloneable {
  var value: Int

  func clone() -> Self { NCInt(value: value) }
}

@available(SwiftStdlib 6.6, *)
func testMyArrayLiterals(a: Int, b: Double, nci: borrowing NCInt, f: Float) {
  acceptMyArray([a, a])
  acceptMyArray([b, b])
  acceptMyArray([17, 42])
  acceptMyArray([nci, nci, nci])

  acceptMyArray([f, f]) // expected-error{{generic struct 'MyArray' requires that 'Float' conform to 'Cloneable'}}
}
