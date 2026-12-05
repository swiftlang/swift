// RUN: %target-typecheck-verify-swift

class Base {
  func f<each T: Equatable>(_: repeat each T) {}
}

class DerivedBad: Base {
  // FIXME: The diagnostic should explain why, but this is not a new issue...

  override func f<T>(_: T) {}
  // expected-error@-1 {{method does not override any method from its superclass}}
}

class DerivedGood1: Base {
  override func f<each T: Equatable>(_: repeat each T) {}
}

class DerivedGood2: Base {
  override func f<each T>(_: repeat each T) {}
}
