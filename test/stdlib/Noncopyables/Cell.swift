// RUN: %target-run-simple-swift(-enable-experimental-feature Cells -enable-experimental-feature Lifetimes)
// RUN: %target-run-simple-swift(-O -enable-experimental-feature Cells -enable-experimental-feature Lifetimes)

// REQUIRES: executable_test
// REQUIRES: swift_feature_Cells
// REQUIRES: swift_feature_Lifetimes
// XFAIL: swift_test_mode_optimize_none_with_opaque_values

import StdlibUnittest

struct Person {
  var age: Int
}

struct Token: ~Copyable {
  var id: Int
}

// Large enough to be passed indirectly, so `Ref` refers to it by pointer.
struct Big {
  var a = 1, b = 2, c = 3, d = 4, e = 5, f = 6, g = 7, h = 8
}

@available(SwiftStdlib 6.4, *)
func readThroughCell<T: ~Copyable, R>(
  _ ref: Ref<T>, _ body: (borrowing T) -> R
) -> R {
  ref.cell().value.withUnsafePointer { unsafe body($0.pointee) }
}

let suite = TestSuite("Cell")

if #available(SwiftStdlib 6.4, *) {

suite.test("MutableCell basics") {
  let cell = MutableCell(Person(age: 1))
  expectEqual(cell.value.age, 1)

  cell.value.age += 1
  expectEqual(cell.value.age, 2)

  cell.set(Person(age: 10))
  expectEqual(cell.value.age, 10)

  let old = cell.replace(with: Person(age: 20))
  expectEqual(old.age, 10)
  expectEqual(cell.value.age, 20)

  cell.withUnsafeMutablePointer { unsafe $0.pointee.age = 30 }
  expectEqual(cell.value.age, 30)
}

suite.test("MutableCell.unsafeBorrow") {
  let cell = MutableCell(Token(id: 1))
  expectEqual(unsafe cell.unsafeBorrow.id, 1)

  unsafe cell.unsafeBorrow.id += 41
  expectEqual(unsafe cell.unsafeBorrow.id, 42)

  let old = cell.replace(with: Token(id: 7))
  expectEqual(old.id, 42)
  expectEqual(unsafe cell.unsafeBorrow.id, 7)
}

suite.test("Cell") {
  let cell = Cell(Person(age: 5))
  expectEqual(cell.value.age, 5)
  expectEqual(cell.withUnsafePointer { unsafe $0.pointee.age }, 5)

  let token = Cell(Token(id: 3))
  expectEqual(unsafe token.unsafeBorrow.id, 3)

  // The former name still works.
  let alias: ConstCell<Person> = ConstCell(Person(age: 6))
  expectEqual(alias.value.age, 6)
}

func bumpAll(_ people: Span<MutableCell<Person>>) {
  for i in people.indices {
    people[i].value.age += 1
  }
}

suite.test("MutableSpan.mutableCells") {
  var array = [Person(age: 1), Person(age: 2), Person(age: 3)]
  do {
    let cells = array.mutableSpan.mutableCells()
    expectEqual(cells.count, 3)

    // Two aliases of the same storage may both mutate it.
    let alias = cells
    bumpAll(cells)
    alias[0].value.age += 100
    expectEqual(cells[0].value.age, 102)
  }
  expectEqual(array.map(\.age), [102, 3, 4])
}

suite.test("Span.cells") {
  let array = [Person(age: 1), Person(age: 2)]
  let cells = array.span.cells()
  expectEqual(cells.count, 2)
  expectEqual(cells[0].value.age, 1)
  expectEqual(cells[1].value.age, 2)
}

suite.test("MutableRef.mutableCell") {
  var person = Person(age: 1)
  do {
    let ref = MutableRef(&person).mutableCell()
    let alias = ref
    ref.value.value.age += 1
    alias.value.value.age += 10
    expectEqual(ref.value.value.age, 12)
  }
  expectEqual(person.age, 12)

  var token = Token(id: 1)
  do {
    let ref = MutableRef(&token).mutableCell()
    let old = ref.value.replace(with: Token(id: 2))
    expectEqual(old.id, 1)
  }
  expectEqual(token.id, 2)
}

suite.test("Ref.cell") {
  // Small values may be held inline by `Ref`.
  let x = 42
  let intRef = Ref(x)
  expectEqual(intRef.cell().value.value, 42)
  expectEqual(readThroughCell(intRef) { $0 }, 42)

  let person = Person(age: 9)
  // The result depends on a borrow of the `Ref` itself, so the `Ref` must be
  // bound to a variable rather than used as a temporary.
  let personRef = Ref(person)
  expectEqual(personRef.cell().value.value.age, 9)

  let token = Token(id: 11)
  let tokenRef = Ref(token)
  expectEqual(unsafe tokenRef.cell().value.unsafeBorrow.id, 11)
  expectEqual(readThroughCell(tokenRef) { $0.id }, 11)

  // Values referenced by pointer are accessed in place.
  var big = Big()
  let bigAddress = unsafe withUnsafePointer(to: &big) { unsafe UnsafeRawPointer($0) }
  let bigRef = unsafe Ref(
    unsafeAddress: bigAddress.assumingMemoryBound(to: Big.self), borrowing: big)
  expectEqual(bigRef.cell().value.value.h, 8)
  let cellAddress = bigRef.cell().value.withUnsafePointer { unsafe UnsafeRawPointer($0) }
  expectEqual(cellAddress, bigAddress)
  expectEqual(readThroughCell(bigRef) { $0.e }, 5)
}

}

runAllTests()
