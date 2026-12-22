class Ungulate<T> {}
class Horse<T: Sequence>: Ungulate<T.Element> {}
struct Barn<T, U: Ungulate<T>> {}

extension Barn where U: Horse<Array<Int>> {
  func f(x: T) -> Int {
    return x  // okay!
  }
}
