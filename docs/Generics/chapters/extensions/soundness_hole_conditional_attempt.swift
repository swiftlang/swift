extension BrewPub: Bar where T: Comparable {
  typealias Beer = String
  func brew() -> String { return "" }
}

extension BrewPub: Pub where T: Hashable {
  typealias Beer = Float  // okay
  func pour() -> Float { return 1.0 }
}
