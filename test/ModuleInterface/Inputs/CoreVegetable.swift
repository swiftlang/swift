@available(macOS 10.8, *)
@_originallyDefinedIn(module: "CoreSoup", macOS 10.10)
public struct Vegetable {
  public init() {}
}

public protocol Garden {
  associatedtype Produce

  var harvest: Produce { get }
}

@available(macOS 10.15, *)
@_originallyDefinedIn(module: "CoreSoup", macOS 10.15)
public struct VegetableGarden : Garden {
  public init() {}

  public var harvest: some Any { Vegetable() }
}

public struct Basket {
  public init() {}
}

extension Basket {
  public struct Peppers {
    public init() {}
  }
}

public func harvestGarden() {
  let harvest = VegetableGarden().harvest
  _ = harvest
}
