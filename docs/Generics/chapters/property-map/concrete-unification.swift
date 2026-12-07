protocol Base {
  associatedtype A
  associatedtype B
}

protocol Derived: Base where A == Array<B> {}

func algorithmSix<T: Derived>(_: T) where T.A == Array<Int> {...}
