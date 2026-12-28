// rdar://188271308
// RUN: %target-typecheck-verify-swift

final class R {
  static func get() -> R! { nil }
}

func test(_ o: R) {
  _ = o.missing(R.get()!) // expected-error {{value of type 'R' has no member 'missing'}}
}
