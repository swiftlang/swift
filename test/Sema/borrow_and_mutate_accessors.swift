// RUN: %target-typecheck-verify-swift -enable-experimental-feature CoroutineAccessors

// REQUIRES: swift_feature_CoroutineAccessors

public class Klass {
  var _i: Int = 0
}

struct Struct {
  var _i: Int = 0
  var _k: Klass

  var k1: Klass {
    consuming borrow { // expected-error{{a 'borrow' accessor cannot be declared consuming}}
      return _k
    }
    consuming mutate { // expected-error{{a 'mutate' accessor cannot be declared consuming}}
      return &_k
    }
  }

  var k2: Klass {
    nonmutating borrow {
      return _k
    }
    mutating mutate {
      return &_k
    }
  }

  var k3: Klass {
    borrowing borrow {
      return _k
    }
    borrowing mutate { // expected-error{{a 'mutate' accessor cannot be declared borrowing}}
      return &_k // expected-error{{'&' may only be used to pass an argument to inout parameter}}
    }
  }
}

extension Struct {
  var i: Int {
    borrow {
      return 0
    }
    mutate {
      return &_i
    }
  }
}

let global_klass = Klass()

enum E {

}

extension E {
  var global_k: Klass {
    borrow {
      return global_klass
    }
  }
}

protocol P {
  var name: String { borrow }
  var phone: String { borrow mutate }
  var address: String { mutate } // expected-error{{variable with a 'mutate' accessor must also have a 'borrow' accessor}}
}

public protocol Q {
  var id: NonTrivial { borrow mutate } // expected-note{{protocol requires property 'id' with type 'NonTrivial'}} // expected-note{{protocol requires property 'id' with type 'NonTrivial'}} // expected-note{{protocol requires property 'id' with type 'NonTrivial'}} // expected-note{{protocol requires property 'id' with type 'NonTrivial'}}

}

public struct NonTrivial {
  public var k: Klass
}

// Protocol requirements witnessed via borrow/mutate accessors
struct S1 : Q {
  var _id: NonTrivial

  var id: NonTrivial {
    borrow {
      return _id
    }
    mutate {
      return &_id
    }
  }
}

// Protocol requirements witnessed via stored property
struct S2 : Q {
  var id: NonTrivial
}
 
public struct S3 : Q { // expected-error{{type 'S3' does not conform to protocol 'Q'}} // expected-note{{add stubs for conformance}}
  public var _id: NonTrivial

  public var id: NonTrivial { // expected-error {{candidate is not a stored property or a computed property with borrow/mutate accessor, but protocol requires it}}
    _read {
      yield _id
    }
    _modify {
      yield &_id
    }
  }
}

struct S4 : Q { // expected-error{{type 'S4' does not conform to protocol 'Q'}} // expected-note{{add stubs for conformance}}

  var _id: NonTrivial

  var id: NonTrivial { // expected-error {{candidate is not a stored property or a computed property with borrow/mutate accessor, but protocol requires it}}
    get {
      return _id
    }
    set {
      _id = newValue
    }
  }
}

struct S5 : Q {
  var _id: NonTrivial
}

extension S5 {
  var id: NonTrivial {
    borrow  {
      return _id
    }
    mutate {
      return &_id
    }
  }
}

struct S6 : Q { // expected-error{{type 'S6' does not conform to protocol 'Q'}} // expected-note{{add stubs for conformance}}
  var _id: NonTrivial
}

extension S6 {
  var id: NonTrivial { // expected-error{{candidate is not a stored property or a computed property with borrow/mutate accessor, but protocol requires it}}
    get {
      return _id
    }
    set {
      _id = newValue
    }
  }
}

public struct S7 : Q { // expected-error{{type 'S7' does not conform to protocol 'Q'}} // expected-note{{add stubs for conformance}}
  public var _id: NonTrivial

  public var id: NonTrivial { // expected-error {{candidate is not a stored property or a computed property with borrow/mutate accessor, but protocol requires it}}
    yielding borrow {
      yield _id
    }
    yielding mutate {
      yield &_id
    }
  }
}

// Borrow and mutate accessors with property observers
struct S8 {
  var _i: Int

  var i: Int {
    borrow {
      return _i
    }
    mutate {
      return &_i
    }
    willSet {} // expected-error {{'willSet' cannot be provided together with a 'borrow' accessor}}
    didSet {} // expected-error {{'didSet' cannot be provided together with a 'borrow' accessor}}
  }
}

// Borrow and mutate accessors with 'lazy' properties
struct S9 {
  var _i: Int = 0

  lazy var i: Int { // expected-error {{'lazy' cannot be used on a computed property}}
                    // expected-error@-1 {{lazy properties must have an initializer}}
    borrow {
      return _i
    }
  }
}

struct S10 {
  var _i: Int = 0

  lazy var i: Int { // expected-error {{'lazy' cannot be used on a computed property}}
                    // expected-error@-1 {{lazy properties must have an initializer}}
    borrow {
      return _i
    }
  }
}

protocol CxxStorage: AnyObject {
  associatedtype State: ~Copyable

  @unsafe
  var swiftStateRawSlot: UnsafeMutableRawPointer? { get set }
}

extension CxxStorage where State: ~Copyable {
  @export(interface)
  @safe
  var state: State {
    @_unsafeSelfDependentResult
    borrow {
      unsafe self.swiftStateRawSlot!.assumingMemoryBound(to: State.self).pointee
    }
    @_unsafeSelfDependentResult
    mutate {
      unsafe &self.swiftStateRawSlot!.assumingMemoryBound(to: State.self).pointee
    }
  }
}

