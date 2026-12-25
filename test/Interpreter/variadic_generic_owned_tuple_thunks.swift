// RUN: %target-run-simple-swift(-target %target-swift-5.9-abi-triple)
// REQUIRES: executable_test

// The closure, witness and vtable thunks must transfer ownership of each
// tuple element to the pack exactly once.
protocol Sink {
  associatedtype Input
  func accept(_ input: consuming Input)
}

class Base<Input> {
  func accept(_ input: consuming Input) { fatalError() }
}

final class Receiver<each T>: Base<(repeat each T)>, Sink {
  typealias Input = (repeat each T)
  override func accept(_ input: consuming (repeat each T)) {}
}

@inline(never)
func call<T>(_ value: T, _ body: (consuming T) -> Void) {
  body(value)
}

@inline(never)
func send<S: Sink>(_ sink: S, _ value: S.Input) {
  sink.accept(value)
}

@inline(never)
func dispatch<T>(_ base: Base<T>, _ value: T) {
  base.accept(value)
}

func exercise<each T>(_ values: repeat each T) {
  let receiver = Receiver<repeat each T>()
  let body: (consuming (repeat each T)) -> Void = { _ in }
  call((repeat each values), body)
  send(receiver, (repeat each values))
  dispatch(receiver, (repeat each values))
}

final class Token {}
weak var ref: Token?
do {
  let token = Token()
  ref = token
  exercise(token, "text")
  precondition(ref === token)
}
precondition(ref == nil)
