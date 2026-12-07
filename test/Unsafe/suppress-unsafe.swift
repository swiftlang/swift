// 'unsafe_without_unsafe' warnings that are covered by an 'unsafe' expression
// are still emitted as suppressed warnings.

// RUN: %target-typecheck-verify-swift -Waudit StrictMemorySafety -Waudit AlwaysUnsafe -strict-memory-safety -enable-experimental-feature AlwaysUnsafeAttribute

// REQUIRES: swift_sarif

@unsafe func unsafeFn() { }
@unsafe(always) func alwaysUnsafeFn() { }

@unsafe struct RawIterator: IteratorProtocol {
  var current = 0
  mutating func next() -> Int? { nil }
}

struct UnsafeSequence: @unsafe Sequence {  // expected-suppressed-warning {{conformance of 'UnsafeSequence' to protocol 'Sequence' involves unsafe code; use '@unsafe' to indicate that the conformance is not memory-safe}}
  // expected-suppressed-note@-1 {{unsafe type 'RawIterator' cannot satisfy safe associated type 'Iterator'}}
  @unsafe func makeIterator() -> RawIterator { preconditionFailure() }
  
  var underestimatedCount: Int { preconditionFailure() }
  func _customContainsEquatableElement(_ element: Self.Iterator.Element) -> Bool? { preconditionFailure() }
  __consuming func _copyToContiguousArray() -> ContiguousArray<Self.Element> { preconditionFailure() }
}

struct AlwaysUnsafeSequence: @unsafe Sequence { // expected-suppressed-warning {{conformance of 'AlwaysUnsafeSequence' to protocol 'Sequence' involves unsafe code; use '@unsafe' to indicate that the conformance is not memory-safe}}
  // expected-suppressed-note@-1 {{unsafe type 'RawIterator' cannot satisfy safe associated type 'Iterator'}}
  @unsafe(always) func makeIterator() -> RawIterator { preconditionFailure() }

  var underestimatedCount: Int { preconditionFailure() }
  func _customContainsEquatableElement(_ element: Self.Iterator.Element) -> Bool? { preconditionFailure() }
  __consuming func _copyToContiguousArray() -> ContiguousArray<Self.Element> { preconditionFailure() }
}

func testForAlways() {
  for unsafe n in AlwaysUnsafeSequence() { // expected-suppressed-warning {{for-in loop uses constructs that are very hard to use correctly and must be marked with 'unsafe'}}
    // expected-suppressed-note@-1 {{reference to unsafe instance method 'makeIterator()'}}
    print(n)
  }

  for n in AlwaysUnsafeSequence() { // expected-error {{for-in loop uses constructs that are very hard to use correctly and must be marked with 'unsafe'}}
    // expected-note@-1 {{reference to unsafe instance method 'makeIterator()'}}
    print(n)
  }
}

func testFor() {
  for unsafe n in UnsafeSequence() { // expected-suppressed-warning {{for-in loop uses unsafe constructs but is not marked with 'unsafe'}}
    // expected-suppressed-note@-1 {{reference to unsafe instance method 'makeIterator()'}}
    // expected-suppressed-note@-2 {{argument 'self' in call to instance method 'next' has unsafe type 'inout RawIterator'}}
    // expected-suppressed-note@-3 {{reference to var '$n$generator' involves unsafe type 'RawIterator'}}
    print(n)
  }

  for n in UnsafeSequence() { // expected-warning {{for-in loop uses unsafe constructs but is not marked with 'unsafe'}}
    // expected-note@-1 {{reference to unsafe instance method 'makeIterator()'}}
    // expected-note@-2 {{argument 'self' in call to instance method 'next' has unsafe type 'inout RawIterator'}}
    // expected-note@-3 {{reference to var '$n$generator' involves unsafe type 'RawIterator'}}
    print(n)
  }
}

func testAlways() {
  unsafe alwaysUnsafeFn()  // expected-suppressed-warning {{expression uses constructs that are very hard to use correctly and must be marked with 'unsafe'}}
  // expected-suppressed-note@-1 {{reference to unsafe global function 'alwaysUnsafeFn()'}}
  alwaysUnsafeFn()  // expected-error {{expression uses constructs that are very hard to use correctly and must be marked with 'unsafe'}}
  // expected-note@-1 {{reference to unsafe global function 'alwaysUnsafeFn()'}}
}

func test() {
  unsafe unsafeFn() // expected-suppressed-warning {{expression uses unsafe constructs but is not marked with 'unsafe'}}
  // expected-suppressed-note@-1 {{reference to unsafe global function 'unsafeFn()'}}
  unsafeFn() // expected-warning {{expression uses unsafe constructs but is not marked with 'unsafe'}}
  // expected-note@-1 {{reference to unsafe global function 'unsafeFn()'}}
}
