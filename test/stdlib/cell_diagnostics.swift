// RUN: %target-typecheck-verify-swift -enable-experimental-feature Cells -enable-experimental-feature Lifetimes -strict-memory-safety

// REQUIRES: swift_feature_Cells
// REQUIRES: swift_feature_Lifetimes

struct Person {
  var age: Int
}

@available(SwiftStdlib 6.4, *)
func constCellIsReadOnly(_ people: Span<Cell<Person>>) {
  people[0].value.age += 1 // expected-error{{left side of mutating operator isn't mutable: 'value' is a get-only property}}
}

@available(SwiftStdlib 6.4, *)
func unsafeBorrowIsUnsafe(_ cell: borrowing MutableCell<Person>,
                          _ constCell: borrowing Cell<Person>) {
  _ = cell.unsafeBorrow.age // expected-warning{{expression uses unsafe constructs but is not marked with 'unsafe'}}
  // expected-note@-1{{reference to unsafe property 'unsafeBorrow'}}
  _ = constCell.unsafeBorrow.age // expected-warning{{expression uses unsafe constructs but is not marked with 'unsafe'}}
  // expected-note@-1{{reference to unsafe property 'unsafeBorrow'}}
}

@available(SwiftStdlib 6.4, *)
@_lifetime(copy span)
func cellsEscape(_ span: consuming MutableSpan<Person>) -> Span<MutableCell<Person>> {
  span.mutableCells()
}

@available(SwiftStdlib 6.4, *)
@_lifetime(copy ref)
func refEscape(_ ref: consuming MutableRef<Person>) -> Ref<MutableCell<Person>> {
  ref.mutableCell()
}

@available(SwiftStdlib 6.4, *)
@_lifetime(copy span)
func constCellsEscape(_ span: Span<Person>) -> Span<Cell<Person>> {
  span.cells()
}

@available(SwiftStdlib 6.4, *)
func refConstCellIsReadOnly(_ ref: Ref<Person>) {
  ref.cell().value.value.age += 1 // expected-error{{left side of mutating operator isn't mutable: 'value' is a get-only property}}
}

@available(SwiftStdlib 6.4, *)
@_lifetime(borrow ref)
func constCellOfRef(_ ref: Ref<Person>) -> Ref<Cell<Person>> {
  ref.cell()
}
