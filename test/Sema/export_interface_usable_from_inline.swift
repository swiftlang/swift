// RUN: %target-typecheck-verify-swift

@export(interface) internal func internalSymbol(_ x: Int) -> Int { x &+ 1 }
@export(interface) private func privateSymbol(_ x: Int) -> Int { x &+ 2 }
@export(interface) internal var property: Int { 42 }

@export(implementation) public func use(_ x: Int) -> Int {
  internalSymbol(x) + privateSymbol(x) + property
}
