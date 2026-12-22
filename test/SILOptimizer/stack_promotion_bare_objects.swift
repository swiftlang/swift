// RUN: %empty-directory(%t)
// RUN: %target-build-swift -O -module-name main %s -o %t/a.out
// RUN: %target-codesign %t/a.out
// RUN: %target-run %t/a.out | %FileCheck %s --check-prefix=OUTPUT
// RUN: %target-build-swift -O -wmo -module-name main %s -o %t/a-wmo.out
// RUN: %target-codesign %t/a-wmo.out
// RUN: %target-run %t/a-wmo.out | %FileCheck %s --check-prefix=OUTPUT
// RUN: %target-build-swift -Osize -module-name main %s -o %t/a-size.out
// RUN: %target-codesign %t/a-size.out
// RUN: %target-run %t/a-size.out | %FileCheck %s --check-prefix=OUTPUT
// RUN: %target-swift-frontend -O -module-name main -emit-sil %s | %FileCheck %s --check-prefix=SIL
// RUN: %target-swift-frontend -O -module-name main -emit-ir %s | %FileCheck %s --check-prefix=IR

// REQUIRES: executable_test
// REQUIRES: optimized_stdlib

// End-to-end tests for "bare" stack-promoted objects.
//
// StackPromotion allocates a non-escaping object on the stack. If nothing but
// stored-property accesses and the devirtualized, inlined deallocation use the
// object, StripObjectHeaders marks it `[bare]`, and IRGen skips
// swift_initStackObject: the object header is never initialized. Every
// dealloc_ref of such an object must then be lowered as a no-op. A dealloc_ref
// that IRGen fails to trace back to its stack allocation calls
// swift_deallocClassInstance, which reads the uninitialized header.
//
// Each function below produces a bare object whose dealloc_ref reaches the
// allocation in a different way. The SIL checks make sure that each object is
// still promoted and bare, so that the run lines keep testing what they are
// meant to. The IR checks make sure that IRGen emits no runtime deallocation
// for it, and the run lines make sure that the program works.

final class Cell {
  var v: Int
  init(_ v: Int) { self.v = v }
}

final class ArrayCell {
  var a: Int
  var b: [Int]
  init(_ a: Int, _ b: [Int]) { self.a = a; self.b = b }
}

final class StringCell {
  var s: String
  init(_ s: String) { self.s = s }
}

@inline(never) func isOdd(_ i: Int) -> Bool { i & 1 == 1 }
@inline(never) func sink(_ i: Int) { if i == -12345 { print("unexpected") } }

// Keeps an object in memory: the optimizer can't replace a stored property
// with SSA values while its address is passed to a function that isn't
// inlined. Only the property's address is passed, so the object can still be
// bare. Without this, the optimizer can eliminate an ArrayCell entirely on
// platforms where all of its Array operations are inlined.
@inline(never) func touch(_ i: inout Int) { if i == -12345 { print("unexpected") } }

// The object is mutated in a loop and its lifetime ends in one place.
// SIL-LABEL: sil hidden [noinline] @$s4main9loopCountySiSaySiGF :
// SIL:         alloc_ref [bare] [stack] $ArrayCell
// SIL:       } // end sil function '$s4main9loopCountySiSaySiGF'
// IR-LABEL:  define {{.*}} @"$s4main9loopCountySiSaySiGF"(
// IR-NOT:      @swift_deallocClassInstance
// IR:        {{^}}}
@inline(never) func loopCount(_ a: [Int]) -> Int {
  let c = ArrayCell(0, [])
  for x in a {
    c.a += x
    c.b.append(x)
    touch(&c.a)
  }
  return c.a * 100 + c.b.count
}

// The lifetime ends both inside the loop (early return) and after it.
// SIL-LABEL: sil hidden [noinline] @$s4main11earlyReturnySiSaySiGF :
// SIL:         alloc_ref [bare] [stack] $ArrayCell
// SIL:       } // end sil function '$s4main11earlyReturnySiSaySiGF'
// IR-LABEL:  define {{.*}} @"$s4main11earlyReturnySiSaySiGF"(
// IR-NOT:      @swift_deallocClassInstance
// IR:        {{^}}}
@inline(never) func earlyReturn(_ a: [Int]) -> Int {
  let c = ArrayCell(0, [])
  for x in a {
    if x < 0 { return c.a }
    c.a += x
    c.b.append(x)
    touch(&c.a)
  }
  return c.a * 100 + c.b.count
}

// The object is carried around a loop inside a struct phi.
struct Wrap {
  var c: StringCell
  var i: Int
}
// SIL-LABEL: sil hidden [noinline] @$s4main11structCarryySSSiF :
// SIL:         alloc_ref [bare] [stack] $StringCell
// SIL:       } // end sil function '$s4main11structCarryySSSiF'
// IR-LABEL:  define {{.*}} @"$s4main11structCarryySSSiF"(
// IR-NOT:      @swift_deallocClassInstance
// IR:        {{^}}}
@inline(never) func structCarry(_ n: Int) -> String {
  var w = Wrap(c: StringCell("x"), i: 0)
  while w.i < n {
    w.c.s += "\(w.i)"
    w.i += 1
  }
  return w.c.s
}

// The object is carried around a loop inside a tuple phi.
// SIL-LABEL: sil hidden [noinline] @$s4main10tupleCarryyS2iF :
// SIL:         alloc_ref [bare] [stack] $ArrayCell
// SIL:       } // end sil function '$s4main10tupleCarryyS2iF'
// IR-LABEL:  define {{.*}} @"$s4main10tupleCarryyS2iF"(
// IR-NOT:      @swift_deallocClassInstance
// IR:        {{^}}}
@inline(never) func tupleCarry(_ n: Int) -> Int {
  var t = (ArrayCell(1, []), 0)
  while t.1 < n {
    t.0.a = t.0.a &* 2
    touch(&t.0.a)
    t.0.b.append(t.1)
    t.1 += 1
  }
  return t.0.a + t.0.b.reduce(0, +)
}

// A property wrapper's storage object is a field of a loop-carried iterator.
// The reference operand of the devirtualized begin_dealloc_ref is extracted
// from the iterator phi, so only its allocation operand leads back to the
// alloc_ref (rdar://194468063).
@propertyWrapper
final class Ref<T> {
  var wrappedValue: T
  init(wrappedValue: T) { self.wrappedValue = wrappedValue }
}

struct Iter<C: Collection>: IteratorProtocol {
  @Ref private var elements: C
  private var position: C.Index

  init(_ c: C) {
    elements = c
    position = c.startIndex
  }

  mutating func next() -> C.Element? {
    if position == elements.endIndex { return nil }
    let e = elements[position]
    elements.formIndex(after: &position)
    return e
  }

  var hasNext: Bool { position < elements.endIndex }
}

// SIL-LABEL: sil hidden [noinline] @$s4main15wrappedIteratorySSSayypGF :
// SIL:         alloc_ref [bare] [stack] $Ref<Array<Any>>
// SIL:       } // end sil function '$s4main15wrappedIteratorySSSayypGF'
// IR-LABEL:  define {{.*}} @"$s4main15wrappedIteratorySSSayypGF"(
// IR-NOT:      @swift_deallocClassInstance
// IR:        {{^}}}
@inline(never) func wrappedIterator(_ a: [Any]) -> String {
  var iter = Iter(a)
  var s = ""
  while let x = iter.next() {
    s += "\(x):\(!iter.hasNext):"
  }
  return s
}

// Two objects, one of which is selected dynamically.
// SIL-LABEL: sil hidden [noinline] @$s4main6selectyS2iF :
// SIL:         alloc_ref [bare] [stack] $Cell
// SIL:         alloc_ref [bare] [stack] $Cell
// SIL:       } // end sil function '$s4main6selectyS2iF'
// IR-LABEL:  define {{.*}} @"$s4main6selectyS2iF"(
// IR-NOT:      @swift_deallocClassInstance
// IR:        {{^}}}
@inline(never) func select(_ k: Int) -> Int {
  let c1 = Cell(k)
  let c2 = Cell(k * 2)
  let c = isOdd(k) ? c1 : c2
  for _ in 0..<3 {
    c.v += 1
    sink(c.v)
  }
  return c1.v * 1000 + c2.v
}

// An object allocated in a loop, mutated in an inner loop.
// SIL-LABEL: sil hidden [noinline] @$s4main10nestedLoopyS2iF :
// SIL:         alloc_ref [bare] [stack] $ArrayCell
// SIL:       } // end sil function '$s4main10nestedLoopyS2iF'
// IR-LABEL:  define {{.*}} @"$s4main10nestedLoopyS2iF"(
// IR-NOT:      @swift_deallocClassInstance
// IR:        {{^}}}
@inline(never) func nestedLoop(_ n: Int) -> Int {
  var t = 0
  for i in 0..<n {
    let c = ArrayCell(i, [i])
    for j in 0..<i {
      c.a += j
      c.b.append(j)
      touch(&c.a)
    }
    t += c.a + c.b.count
  }
  return t
}

// OUTPUT: loopCount: 603
print("loopCount: \(loopCount([1, 2, 3]))")
// OUTPUT: earlyReturn: 603 1
print("earlyReturn: \(earlyReturn([1, 2, 3])) \(earlyReturn([1, -2, 3]))")
// OUTPUT: structCarry: x01234
print("structCarry: \(structCarry(5))")
// OUTPUT: tupleCarry: 79
print("tupleCarry: \(tupleCarry(6))")
// OUTPUT: wrappedIterator: 1:false:two:false:3.0:true:
print("wrappedIterator: \(wrappedIterator([1, "two", 3.0]))")
// OUTPUT: select: 6006 4011
print("select: \(select(3)) \(select(4))")
// OUTPUT: nestedLoop: 35
print("nestedLoop: \(nestedLoop(5))")
// OUTPUT: done
print("done")
// RUN: %target-swift-frontend -enable-sil-opaque-values -O -module-name main -emit-sil %s > /dev/null
// RUN: %target-swift-frontend -enable-sil-opaque-values -O -module-name main -emit-ir %s > /dev/null
