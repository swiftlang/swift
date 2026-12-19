// RUN: %target-swift-frontend -plugin-path %swift-plugin-dir -strict-concurrency=targeted -target %target-swift-5.1-abi-triple -emit-sil -verify -o /dev/null %s
// RUN: %target-swift-frontend -plugin-path %swift-plugin-dir -strict-concurrency=complete -verify-additional-prefix complete- -target %target-swift-5.1-abi-triple -emit-sil -verify -o /dev/null %s

// REQUIRES: concurrency

@available(SwiftStdlib 5.1, *)
struct TL {
  @TaskLocal // expected-note{{in expansion of macro 'TaskLocal' on static property 'number' here}}
  static var number: Int = 0
  /*
  expected-expansion@-2:29{{
    expected-note@1:20{{change 'let' to 'var' to make it mutable}}
  }}
  */

  @TaskLocal
  static var someNil: Int?

  // expected-note@+1{{in expansion of macro 'TaskLocal' on static property 'noValue' here}}
  @TaskLocal // expected-error{{@TaskLocal' property must have default value, or be optional}}
  static var noValue: Int // expected-note{{'noValue' declared here}}
  /*
  expected-expansion@-2:26{{
    expected-error@3:9{{cannot find '$noValue' in scope; did you mean 'noValue'?}}
  }}
  */

  @TaskLocal // expected-error{{'@TaskLocal' can only be applied to 'static' property}}
  var notStatic: String?
}

@TaskLocal
var global: Int = 0

class NotSendable {}

@available(SwiftStdlib 5.1, *)
func test () async {
  TL.number = 10 // expected-error{{cannot assign to property: 'number' is a get-only property}}

  TL.$number = 10 // expected-error{{cannot assign value of type 'Int' to type 'TaskLocal<Int>'}}
  // expected-error@-1{{cannot assign to property: '$number' is a 'let' constant}}

  let _: Int = TL.number
  let _: Int = TL.$number.get()
}

@TaskLocal // expected-error{{'@TaskLocal' can only be applied to properties}}
func test() {}

class X {
  @TaskLocal // expected-error{{'@TaskLocal' can only be applied to properties}}
  static func test() {
  }
}

@TaskLocal struct NotAProperty {} // expected-error{{'@TaskLocal' can only be applied to properties}}
