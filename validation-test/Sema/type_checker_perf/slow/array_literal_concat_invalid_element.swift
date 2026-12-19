// RUN: %target-typecheck-verify-swift -solver-scope-threshold=32000
// REQUIRES: tools-release,no_asan

// Invalid expression: One element of an array literal that is concatenated
// with another array has its arguments out of order.
//
// The solver establishes that there is no solution quickly, but diagnostic
// mode then enumerates every equally-scored combination of the choices that
// have nothing to do with the mistake and runs out of budget. The mistake is
// pointed out as the possible cause.

struct Dependency: ExpressibleByStringLiteral {
  init(stringLiteral: String) {}
  static func product(name: String, package: String) -> Dependency { fatalError() }
}

struct Target {
  static func target(name: String, dependencies: [Dependency] = [],
                     path: String? = nil) -> Target { fatalError() }
  static func target(name: String, dependencies: [Dependency] = [],
                     path: String? = nil, sources: [String]? = nil) -> Target { fatalError() }
  static func target(name: String, dependencies: [Dependency] = [],
                     path: String? = nil, sources: [String]? = nil,
                     plugins: [String]? = nil) -> Target { fatalError() }
}

struct Package {
  init(name: String, targets: [Target]) {}
  init(name: String, defaultLocalization: String? = nil, targets: [Target]) {}
}

let extraTargets: [Target] = []

let package = Package(name: "P", targets: [ // expected-error {{reasonable time}}
  .target(name: "T0", dependencies: ["D0", .product(name: "X", package: "x")], path: "Sources/T0"),
  .target(name: "T1", dependencies: ["D1", .product(name: "X", package: "x")], path: "Sources/T1"),
  .target(name: "T2", dependencies: ["D2", .product(name: "X", package: "x")], path: "Sources/T2"),
  .target(name: "T3", dependencies: ["D3", .product(name: "X", package: "x")], path: "Sources/T3"),
  .target(name: "T4", dependencies: ["D4", .product(name: "X", package: "x")], path: "Sources/T4"),
  .target(name: "T5", dependencies: ["D5", .product(name: "X", package: "x")], path: "Sources/T5"),
  .target(name: "T6", dependencies: ["D6", .product(name: "X", package: "x")], path: "Sources/T6"),
  .target(name: "T7", dependencies: ["D7", .product(name: "X", package: "x")], path: "Sources/T7"),
  .target(name: "Bad", path: "Sources/Bad", plugins: [], sources: []),
  // expected-note@-1 {{possible cause: argument 'sources' must precede argument 'plugins'}}
] + extraTargets)
