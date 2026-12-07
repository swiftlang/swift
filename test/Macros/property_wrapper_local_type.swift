// RUN: %target-typecheck-verify-swift

// A property wrapper and an attached macro with the same name (as SwiftUI's @State): a stored property of a type
// declared in a local context uses the property wrapper, as a local variable does.

@attached(peer) macro m1() = #externalMacro(module: "NoSuchModule", type: "NoSuchMacro")
// expected-warning@-1{{external macro implementation type 'NoSuchModule.NoSuchMacro' could not be found for macro 'm1()'}}

@propertyWrapper
struct m1<T> {
  init(wrappedValue: T) { self.wrappedValue = wrappedValue }
  var wrappedValue: T
  var projectedValue: Int { 0 }
}

func testLocal() {
  // a local variable: the property wrapper
  @m1 var x: Int = 0
  let _: m1<Int> = _x
  let _: Int = $x

  // a stored property of a local type: the property wrapper too
  struct Local {
    @m1 var y: Int = 0

    func test() {
      let _: m1<Int> = _y
      let _: Int = $y
    }
  }
  _ = Local()

  // and of a type nested in one
  struct Outer {
    struct Inner {
      @m1 var z: Int = 0
      func test() { let _: m1<Int> = _z }
    }
  }
  _ = Outer.Inner()

  _ = {
    struct InClosure {
      @m1 var w: Int = 0
      func test() { let _: m1<Int> = _w }
    }
    _ = InClosure()
  }
}
