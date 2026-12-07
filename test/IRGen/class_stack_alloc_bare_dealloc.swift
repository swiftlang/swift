// RUN: %target-swift-frontend -O -module-name test -emit-sil %s | %FileCheck %s --check-prefix=SIL
// RUN: %target-swift-frontend -O -module-name test -emit-ir %s | %FileCheck %s --check-prefix=IR

// REQUIRES: optimized_stdlib

// The Ref object is promoted to the stack and its header is stripped. The
// devirtualized destructor's begin_dealloc_ref names the allocation as its
// allocation operand. Its reference operand is a field of the loop-carried
// Iter struct, so findReferenceRoot cannot get from it to the allocation.
// IRGen must still recognize the dealloc_ref as a stack deallocation; passing
// the bare object to swift_deallocClassInstance reads an uninitialized header.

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

// Note: Assumes non-OSSA form for now.

// SIL-LABEL: sil @$s4test3runySSSayypGF :
// SIL:         [[A:%[0-9]+]] = alloc_ref [bare] [stack] $Ref<Array<Any>>
// SIL:       bb{{[0-9]+}}([[P:%[0-9]+]] : $Iter<Array<Any>>):
// SIL:         [[E:%[0-9]+]] = struct_extract [[P]], #Iter._elements
// SIL:         begin_dealloc_ref [[E]] of [[A]]
// SIL:       } // end sil function '$s4test3runySSSayypGF'

// IR-LABEL: define {{.*}} @"$s4test3runySSSayypGF"
// IR-NOT:     @swift_deallocClassInstance
// IR:       {{^}}}
public func run(_ a: [Any]) -> String {
  var iter = Iter(a)
  var s = ""
  while let x = iter.next() {
    s += "\(x):\(!iter.hasNext):"
  }
  return s
}
