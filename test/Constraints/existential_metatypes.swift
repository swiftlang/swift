// RUN: %target-typecheck-verify-swift

protocol P {}

protocol Q {}

protocol PP: P {}

var qp: Q.Protocol
var pp: P.Protocol = qp // expected-error{{cannot convert value of type '(any Q).Type' to specified type '(any P).Type'}}

var qt: Q.Type
qt = qp // expected-error{{cannot assign value of type '(any Q).Type' to type 'any Q.Type'}}
qp = qt // expected-error{{cannot assign value of type 'any Q.Type' to type '(any Q).Type'}}
var pt: P.Type = qt // expected-error{{cannot convert value of type 'any Q.Type' to specified type 'any P.Type'}}
pt = pp // expected-error{{cannot assign value of type '(any P).Type' to type 'any P.Type'}}
pp = pt // expected-error{{cannot assign value of type 'any P.Type' to type '(any P).Type'}}

var pqt: (P & Q).Type
pt = pqt
qt = pqt


var pqp: (P & Q).Protocol
pp = pqp // expected-error{{cannot assign value of type '(any P & Q).Type' to type '(any P).Type'}}
qp = pqp // expected-error{{cannot assign value of type '(any P & Q).Type' to type '(any Q).Type'}}

var ppp: PP.Protocol
pp = ppp // expected-error{{cannot assign value of type '(any PP).Type' to type '(any P).Type'}}

var ppt: PP.Type
pt = ppt

var at: Any.Type
at = pt

var ap: Any.Protocol
ap = pp // expected-error{{cannot assign value of type '(any P).Type' to type '(any Any).Type'}}
ap = pt // expected-error{{cannot assign value of type 'any P.Type' to type '(any Any).Type'}}

// Meta-metatypes

protocol Toaster {}
class WashingMachine : Toaster {}
class Dryer : WashingMachine {}
class HairDryer {}

let a: Toaster.Type.Protocol = Toaster.Type.self
let b: Any.Type.Type = Toaster.Type.self // expected-error {{cannot convert value of type '(any Toaster.Type).Type' to specified type 'any Any.Type.Type'}}
let c: Any.Type.Protocol = Toaster.Type.self // expected-error {{cannot convert value of type '(any Toaster.Type).Type' to specified type '(any Any.Type).Type'}}
let d: Toaster.Type.Type = WashingMachine.Type.self
let e: Any.Type.Type = WashingMachine.Type.self
let f: Toaster.Type.Type = Dryer.Type.self
let g: Toaster.Type.Type = HairDryer.Type.self // expected-error {{cannot convert value of type 'HairDryer.Type.Type' to specified type 'any Toaster.Type.Type'}}
let h: WashingMachine.Type.Type = Dryer.Type.self // expected-error {{cannot convert value of type 'Dryer.Type.Type' to specified type 'WashingMachine.Type.Type'}}

func generic<T : WashingMachine>(_ t: T.Type) {
  let _: Toaster.Type.Type = type(of: t)
}

// rdar://problem/20780797
protocol P2 {
  init(x: Int)
  var elements: [P2] {get}
}

extension P2 {
  init() { self.init(x: 5) }
}

func testP2(_ pt: P2.Type) {
  pt.init().elements // expected-warning {{expression of type '[any P2]' is unused}}
}

// rdar://problem/21597711
protocol P3 {
  func withP3(_ fn: (P3) -> ())
}

class Something {
  func takeP3(_ p: P3) { }
}


func testP3(_ p: P3, something: Something) {
  p.withP3(Something.takeP3(something))
}

func testIUOToAny(_ t: AnyObject.Type!) { // expected-note {{implicitly unwrapped parameter 't' declared here}}
  let _: Any = t // expected-warning {{coercion of implicitly unwrappable value of type '(any AnyObject.Type)?' to 'Any' does not unwrap optional}}
  // expected-note@-1 {{force-unwrap the value to avoid this warning}}
  // expected-note@-2 {{provide a default value to avoid this warning}}
  // expected-note@-3 {{explicitly cast to 'Any' with 'as Any' to silence this warning}}
}

protocol P4<T> {
  associatedtype T
}

protocol Q4<T> {
  associatedtype T
}

protocol PP4<U>: P4<Self.U.T> {
  associatedtype U: P4<U>
}

func parameterizedExistentials() {
  var qp: (any Q4<Int>).Type
  var pp: (any P4<Int>).Type = qp // expected-error{{cannot convert value of type '(any Q4<Int>).Type' to specified type '(any P4<Int>).Type'}}

  var qt: any Q4<Int>.Type
  qt = qp // expected-error{{cannot assign value of type '(any Q4<Int>).Type' to type 'any Q4<Int>.Type'}}
  qp = qt // expected-error{{cannot assign value of type 'any Q4<Int>.Type' to type '(any Q4<Int>).Type'}}
  var pt: any P4<Int>.Type = qt // expected-error{{cannot convert value of type 'any Q4<Int>.Type' to specified type 'any P4<Int>.Type'}}
  pt = pp // expected-error{{cannot assign value of type '(any P4<Int>).Type' to type 'any P4<Int>.Type'}}
  pp = pt // expected-error{{cannot assign value of type 'any P4<Int>.Type' to type '(any P4<Int>).Type'}}

  var ppp: (any PP4<Int>).Type
  pp = ppp // expected-error{{cannot assign value of type '(any PP4<Int>).Type' to type '(any P4<Int>).Type'}}

  var ppt: any PP4<Int>.Type
  pt = ppt // expected-error {{cannot assign value of type 'any PP4<Int>.Type' to type 'any P4<Int>.Type'}}
}

// https://github.com/swiftlang/swift/issues/83991

func testNestedMetatype() {
  struct S: P {}

  func bar<T>(_ x: T) -> T.Type { }
  func metaBar<T>(_ x: T) -> T.Type.Type { }
  func foo1(_ x: P.Type) {}
  func foo2(_ x: P.Type.Type) { }

  foo1(bar(S.self)) // expected-error {{argument type 'S.Type' does not conform to expected type 'P'}}

  // Make sure we don't crash.
  foo2(bar(S.self))
  foo2(bar(0)) // expected-error {{cannot convert value of type 'Int' to expected argument type 'any P.Type'}}
  foo2(metaBar(0)) // expected-error {{argument type 'Int' does not conform to expected type 'P'}}
}

// https://github.com/swiftlang/swift/issues/90076

func testMetatypeOfExistentialFromGenericSubstitution() {
  func generic<T>(_ x: T) -> T.Type { fatalError() }
  func genericNested<T>(_ x: T) -> T.Type.Type { fatalError() }

  func test(_ x: any P) {
    let _: any P.Type = generic(x) // expected-error {{cannot convert value of type '(any P).Type' to specified type 'any P.Type'}} {{none}}
  }

  func testComposition(_ x: any P & Q) {
    let _: any (P & Q).Type = generic(x) // expected-error {{cannot convert value of type '(any P & Q).Type' to specified type 'any (P & Q).Type'}} {{none}}
    let _: any (P & Q).Type.Type = genericNested(x) // expected-error {{cannot convert value of type '(any P & Q).Type.Type' to specified type 'any (P & Q).Type.Type'}} {{none}}
  }
}

func testMetatypeOfExistentialCastToExistentialMetatype(
  _ p: (any P).Type, _ e: (any Error).Type
) {
  // `any P` does not conform to `P`. No value of type `(any P).Type` can
  // satisfy `any P.Type`.
  _ = p as! any P.Type // expected-warning {{cast from '(any P).Type' to unrelated type 'any P.Type' always fails}}

  // `any Error` does conform to `Error`.
  _ = e as! any Error.Type // expected-warning {{forced cast from '(any Error).Type' to 'any Error.Type' always succeeds; did you mean to use 'as'?}}
}
