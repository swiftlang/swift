// rdar://194629784
// RUN: %target-typecheck-verify-swift

let f: (Int) -> Void = true ? { _ in } : {} // expected-error {{failed to produce diagnostic for expression; please submit a bug report}}
let g: (Int) -> Void = true ? {} : { _ in } // expected-error {{failed to produce diagnostic for expression; please submit a bug report}}
let h = true ? { (_: Int) in } : {} // expected-error {{failed to produce diagnostic for expression; please submit a bug report}}
