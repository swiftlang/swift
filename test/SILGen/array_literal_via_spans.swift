// RUN: %target-swift-emit-silgen-ossa -o /dev/null -enable-sil-opaque-values -enable-experimental-feature CollectionLiteralsWithOwnership %s
// RUN: %target-swift-emit-silgen -Xllvm -sil-print-types -enable-experimental-feature CollectionLiteralsWithOwnership %s | %FileCheck %s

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

// CHECK-LABEL: sil hidden {{.*}}[ossa] @$s23array_literal_via_spans19testMyArrayLiterals1a1b3nci1fySi_SdAA5NCIntVSftF
@available(SwiftStdlib 6.6, *)
func testMyArrayLiterals(a: Int, b: Double, nci: borrowing NCInt, f: Float) {
  // CHECK: [[ARRAY:%.*]] = alloc_stack $InlineArray<2, Int>
  // CHECK: [[GETTER:%.*]] = function_ref @$ss11InlineArrayVsRi__rlE4spans4SpanVyq_Gvg
  // CHECK: function_ref @$s23array_literal_via_spans7MyArrayVA2A9CloneableRzRi_zrlE0A15LiteralElementsACyxGs4SpanVyxG_tcfC
  acceptMyArray([a, a])
}
