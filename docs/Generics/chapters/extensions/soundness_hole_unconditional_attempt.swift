extension BrewPub: Bar {
  typealias Beer = String
  func brew() -> String { return "" }
}

extension BrewPub: Pub {
  typealias Beer = Float  // error: invalid redeclaration
  func pour() -> Float { return 1.0 }
}
