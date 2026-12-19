// RUN: %target-typecheck-verify-swift -solver-scope-threshold=10000

// The first attempt at solving runs out of budget before it gets to the
// invalid call, so the expression is still too complex, but the call is
// pointed out as the possible cause.

struct Target {
  static func target(name: String, sources: [String]? = nil, plugins: [String]? = nil) -> Target { fatalError() }
}

struct Package {
  init(name: String, targets: [Target]) {}
}

let more: [Target] = []

let outOfOrder = Package( // expected-error {{reasonable time}}
  name: "P",
  targets: [
    .target(name: "Bad", plugins: [], sources: []) // expected-note {{possible cause: argument 'sources' must precede argument 'plugins'}}
  ] + more + more + more + more
)

let wrongLabel = Package( // expected-error {{reasonable time}}
  name: "P",
  targets: [
    .target(name: "Bad", source: []) // expected-note {{possible cause: incorrect argument label in call (have 'name:source:', expected 'name:sources:')}}
  ] + more + more + more + more
)
