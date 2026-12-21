class Box<T> {}

protocol PP {
  associatedtype A: Box<B>
  associatedtype B
}

func algorithmThree<T: PP, U: PP, V>(_: T) where V == U.A {...}
