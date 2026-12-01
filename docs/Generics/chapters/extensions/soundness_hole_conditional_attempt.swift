extension BrewPub: Bar where T: Equatable {
  typealias Beer = String
  func brew() -> String { return "" }
}

extension BrewPub: Pub where T: Numeric {
  typealias Beer = Float  // okay
  func pour() -> Float { return 1.0 }
}
