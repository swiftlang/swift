// RUN: %target-swift-emit-silgen-ossa -o /dev/null -verify -enable-sil-opaque-values -Xllvm -sil-print-types -module-name objc_preconcurrency_inout -sdk %S/Inputs -I %S/Inputs -enable-source-import -import-objc-header %S/Inputs/objc_preconcurrency.h %s -disable-objc-attr-requires-foundation-module

// REQUIRES: objc_interop

// Passing an `@Sendable`-typed `@preconcurrency` variable (or an imported
// C/ObjC declaration, which always predates concurrency) as non-`@Sendable`
// `inout` must be diagnosed: the writeback would store a non-`@Sendable`
// value into a `@Sendable`-typed slot. This matches the behavior for
// ordinary (non-`@preconcurrency`) `@Sendable` variables.

@objc protocol P {
  @preconcurrency var sendyHandler: @Sendable () -> Void { get set }
}

func modify(_ v: inout () -> Void) {
  v = {}
}

func testInoutAccess(_ grass: NSTouchGrass) {
  modify(&grass.exceptionHandler) // expected-error{{converting non-Sendable function value to '() -> Void' may introduce data races}}
}

func testProtocolVarAccess(p: P) {
  modify(&p.sendyHandler) // expected-error{{converting non-Sendable function value to '() -> Void' may introduce data races}}
}
