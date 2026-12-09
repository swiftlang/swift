protocol Base {
  associatedtype A
  associatedtype B
}

protocol Derived: Base where A == Array<B> {}

func algorithmFive<T: Derived>(_: T) where T.B == Int {...}
