protocol R {}

protocol Q {}

protocol P {
  associatedtype A: Q
}

func algorithm<T: P, U: P>(_: T) where U.A: R {...}
