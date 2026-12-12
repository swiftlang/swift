# Embedded Swift language restrictions (EmbeddedRestrictions)

Embedded Swift is a subset of the Swift language that that introduces some restrictions on the use of language features to eliminate the need for the Swift runtime. These restrictions are captured by the `EmbeddedRestrictions` diagnostic group.

The Embedded Swift compilation model can produce extremely small binaries without external dependencies, suitable for restricted environments including embedded (microcontrollers) and baremetal setups (no operating system at all), and low-level environments (firmware, kernels, device drivers, low-level components of userspace OS runtimes). While the vast majority of Swift language features are available in Embedded Swift, there are some language features that require the full Swift standard library and runtime, which are not available in Embedded Swift.

Diagnostics in the `EmbeddedRestrictions` group describe those language features that cannot be used in Embedded Swift. These include:

* Dynamic casts to a type involving a protocol are not supported, because Embedded Swift does not include runtime metadata about protocol conformances. For example:

      protocol P: AnyObject { }
      func casting(object: AnyObject) {
        if let p = object as? P { // error: cannot perform a dynamic cast to a type involving protocol 'P' in Embedded Swift
          // ...
        }
      }

* Overriding and `open` generic methods in a class, which are prohibited because they cannot be specialized for every possible call site. For example:

      open class MyGenericClass<T> {
        open func f<U>(value: U) { }  // warning: generic instance method 'f(value:)' in a class cannot be 'open' in Embedded Swift

        func g() { } // okay, not generic relative to the class itself

        class func h() where T: P { }
      }

      class MyGenericSubclass<T>: MyGenericClass<T> {
        override class func h() where T: P { } // warning: generic class method 'h' in a class cannot override another method in Embedded Swift
      }

* Generic methods used on values of protocol type, which are prohibited because they cannot be specialized for every possible call site. For example:

      protocol P: AnyObject {
        func doNothing()
        func doSomething<T>(on value: T)
      }

      func testGenerics<Value: P>(value: value, i: Int) {
        value.doNothing()        // okay
        value.doSomething(on: i) // okay, always specialized
      }

      func testValuesOfProtocolType(value: any P, i: Int) {
        value.doNothing()        // okay
        value.doSomething(on: i) // warning: cannot use generic instance method 'doSomething(on:)' on a value of type 'any P' in Embedded Swift
      }

* Passing a value of protocol type to a generic function that opens the existential, which requires unspecialized generics because the function cannot be specialized for a dynamically-provided type. For example:

      func acceptAny<T>(_ value: T) { }

      func testPassingValueOfProtocolType(value: any P) {
        acceptAny(value)              // warning: cannot open existential type 'any P' when passing it as an argument to global function 'acceptAny' in Embedded Swift
        acceptAny(value as any P)     // okay, passes the existential itself
      }

* Key paths to protocol members, such as `\P.x` or `\(any P).x`, because Embedded Swift has no runtime metadata with which to identify a protocol requirement or to cast a value to a protocol type. Key paths to members of concrete types, and to protocol extension members accessed on a generic type, are fine. Where a key path is used as a function, a closure can be used instead. For example:

      protocol P { var x: Int { get } }
      struct S: P { var x: Int }

      func apply(_ fn: (any P) -> Int) { }

      func testKeyPaths<T: P>(_: T) {
        _ = \S.x               // okay, a member of a concrete type
        _ = \T.x               // error: cannot form a key path to protocol member 'x' in Embedded Swift
        apply(\.x)             // error: cannot form a key path to protocol member 'x' in Embedded Swift
        apply { $0.x }         // okay
      }

* `dynamic` declarations and `@_dynamicReplacement`, because Embedded Swift does not include the runtime support for replacing the implementation of a declaration. Both are ignored, so calls always use the original implementation, and a replacement is an ordinary declaration. For example:

      dynamic func greet() { }        // warning: global function 'greet()' cannot be 'dynamic' in Embedded Swift; 'dynamic' will be ignored

      @_dynamicReplacement(for: greet())
      func greetDifferently() { }     // warning: global function 'greetDifferently()' cannot be a dynamic replacement in Embedded Swift; '@_dynamicReplacement' will be ignored

* Variadic generic functions have limited support. Pack expansion expressions and `for-in repeat` loops must be unrolled, so the body can be specialized for each element of the pack individually. If this unrolling fails, the variadic generic cannot be specialized. Currently, this can happen due to an early exit (e.g. `break`, `throw`) or branch (e.g. `if`) inside the loop. For example:

      func mayThrow<T: BinaryInteger>(_ n: T) -> T throws {}

      func testPackExpansion<each T: BinaryInteger>(_ ts: repeat each T) {
        _ = (repeat 1 + each ts) // okay
        _ = try (repeat mayThrow(each ts)) // error: cannot specialize pack expression or statement in Embedded Swift.
      }

      func sink<T: BinaryInteger>(_ n: T) { }

      func testPackLoop<each T: BinaryInteger>(_ ts: repeat each T) {
        for t in repeat each ts { // okay
          sink(0)
        }
        for t in repeat each ts { // error: cannot specialize pack expression or statement in Embedded Swift.
          if t.bitWidth == 16 {
            sink(0)
          } else {
            sink(t)
          }
        }
      }

## See Also

- [A Vision for Embedded Swift](https://github.com/swiftlang/swift-evolution/blob/main/visions/embedded-swift.md)
