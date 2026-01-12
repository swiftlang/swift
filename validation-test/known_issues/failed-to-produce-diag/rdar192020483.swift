// rdar://192020483
// RUN: %target-typecheck-verify-swift

struct Box<T> {}
struct Wrapper<T> {}
func make<T>(_ value: Wrapper<T>) -> Box<T> { Box() }
func run(_ body: () -> Void) {}
func test(w: Wrapper<Int>) {
  run { // expected-error {{failed to produce diagnostic for expression; please submit a bug report}}
    let x: Box<Int?>? = make(w)
  }
}
