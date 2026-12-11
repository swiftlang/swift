// RUN: %target-typecheck-verify-swift

// https://github.com/swiftlang/swift/issues/95046

// Describing a missing generic requirement must not crash when the
// requirement's generic signature has requirements that depend on 'Self'.

struct Box<Value> {}
struct Token {}

protocol Container<Element> {
  associatedtype Element
}
struct Wrapper: Container {
  typealias Element = Token
}

protocol P1 {
  func f<T: Container>(_: T) where T.Element == Box<Self>
  // expected-note@-1 {{protocol requires function 'f' with type '<T> (T) -> ()'}}
}
struct S1: P1 {} // expected-error {{type 'S1' does not conform to protocol 'P1'}}
// expected-note@-1 {{add stubs for conformance}}

protocol P2 {
  associatedtype A
  func f(_: some Container<Box<A>>)
  // expected-note@-1 {{protocol requires function 'f' with type '(some Container<Box<A>>) -> ()'}}
}
struct S2: P2 { // expected-error {{type 'S2' does not conform to protocol 'P2'}}
  // expected-note@-1 {{add stubs for conformance}}
  typealias A = Token
}

protocol P3 {
  func f<T: Container>(_: T) where T.Element == Box<Self>
  // expected-note@-1 {{protocol requires function 'f' with type '<T> (T) -> ()'}}
}
final class C3: P3 {} // expected-error {{type 'C3' does not conform to protocol 'P3'}}
// expected-note@-1 {{add stubs for conformance}}

protocol P4 {
  func f<T: Container>(_: T) where T.Element == Box<Self>
  // expected-note@-1 {{protocol requires function 'f' with type '<T> (T) -> ()'}}
}
struct S4<U>: P4 {} // expected-error {{type 'S4<U>' does not conform to protocol 'P4'}}
// expected-note@-1 {{add stubs for conformance}}

protocol P5 {
  func f<T: Container>(_: T) where T.Element == Box<Self>
  // expected-note@-1 {{protocol requires function 'f' with type '<T> (T) -> ()'}}
}
struct S5: P5 { // expected-error {{type 'S5' does not conform to protocol 'P5'}}
  // expected-note@-1 {{add stubs for conformance}}
  func f(_: Token) {} // expected-note {{candidate has non-matching type '(Token) -> ()'}}
}

protocol Mutable {
  associatedtype Update
}
protocol P6 {
  associatedtype Message: Mutable
  func f(_: some Container<Box<Message.Update>>)
  // expected-note@-1 {{protocol requires function 'f' with type '(some Container<Box<Message.Update>>) -> ()'}}
}
final class C6<M: Mutable>: P6 { // expected-error {{type 'C6<M>' does not conform to protocol 'P6'}}
  // expected-note@-1 {{add stubs for conformance}}
  typealias Message = M
}

// 'U' conforms to 'Container' only through 'U == A'.
protocol P7 {
  associatedtype A: Container
  func f<T: Container, U>(_: T, _: U) where U == A, T.Element == Box<U.Element>
  // expected-note@-1 {{protocol requires function 'f' with type '<T, U> (T, U) -> ()'}}
}
struct S7: P7 { // expected-error {{type 'S7' does not conform to protocol 'P7'}}
  // expected-note@-1 {{add stubs for conformance}}
  typealias A = Wrapper
}

protocol P8 {
  associatedtype A: Container
  func f<T: Container, U: Container>(_: T, _: U)
    where U.Element == A, T.Element == Box<U.Element.Element>
  // expected-note@-2 {{protocol requires function 'f' with type '<T, U> (T, U) -> ()'}}
}
struct S8: P8 { // expected-error {{type 'S8' does not conform to protocol 'P8'}}
  // expected-note@-1 {{add stubs for conformance}}
  typealias A = Wrapper
}

protocol P9 {
  func f<U: Container, T: Container>(_: T, _: U)
    where U.Element == Self, T.Element == Box<U.Element>
  // expected-note@-2 {{protocol requires function 'f' with type '<U, T> (T, U) -> ()'}}
}
struct S9: P9 {} // expected-error {{type 'S9' does not conform to protocol 'P9'}}
// expected-note@-1 {{add stubs for conformance}}

// A candidate's type hides a protocol's 'Self', but not the parameters of a
// generic conforming type.
protocol P10 {
  func f<T>(_: T, _: Token)
  // expected-note@-1 {{protocol requires function 'f' with type '<T> (T, Token) -> ()'}}
}
extension P10 {
  func f<T>(_: T, _: Box<T>) {}
  // expected-note@-1 {{candidate has non-matching type '<T> (T, Box<T>) -> ()'}}
}
struct S10: P10 {} // expected-error {{type 'S10' does not conform to protocol 'P10'}}
// expected-note@-1 {{add stubs for conformance}}

protocol P11 {
  func f<T>(_: T, _: Token)
  // expected-note@-1 {{protocol requires function 'f' with type '<T> (T, Token) -> ()'}}
}
struct S11<U>: P11 { // expected-error {{type 'S11<U>' does not conform to protocol 'P11'}}
  // expected-note@-1 {{add stubs for conformance}}
  func f<T>(_: T, _: U) {}
  // expected-note@-1 {{candidate has non-matching type '<U, T> (T, U) -> ()'}}
}

protocol P12 {
  func f(_: Token)
  // expected-note@-1 {{protocol requires function 'f' with type '(Token) -> ()'}}
}
extension P12 {
  func f(_: Box<Token>) {}
  // expected-note@-1 {{candidate has non-matching type '(Box<Token>) -> ()'}}
}
struct S12: P12 {} // expected-error {{type 'S12' does not conform to protocol 'P12'}}
// expected-note@-1 {{add stubs for conformance}}
