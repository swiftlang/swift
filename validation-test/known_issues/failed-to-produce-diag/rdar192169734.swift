// rdar://192169734
// RUN: %target-typecheck-verify-swift

func g(_ e: @autoclosure () -> (any Error)?) {}

struct S {
  var id: Int
}

func f(_ s: S?) {
  g(s?.id) // expected-error {{cannot convert value of type 'Int?' to expected argument type '(any Error)?'}}
}
