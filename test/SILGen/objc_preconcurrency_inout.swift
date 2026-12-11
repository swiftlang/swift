// RUN: %target-swift-emit-silgen-ossa -o /dev/null -verify -enable-sil-opaque-values -Xllvm -sil-print-types -module-name objc_preconcurrency_inout -sdk %S/Inputs -I %S/Inputs -enable-source-import -import-objc-header %S/Inputs/objc_preconcurrency.h %s -disable-objc-attr-requires-foundation-module
// RUN: %target-swift-emit-silgen-ossa -o /dev/null -verify -verify-additional-prefix strict- -enable-sil-opaque-values -Xllvm -sil-print-types -module-name objc_preconcurrency_inout -sdk %S/Inputs -I %S/Inputs -enable-source-import -import-objc-header %S/Inputs/objc_preconcurrency.h %s -disable-objc-attr-requires-foundation-module -strict-concurrency=complete

// REQUIRES: objc_interop

// Passing an `@Sendable`-typed `@preconcurrency` variable as non-`@Sendable`
// `inout` is accepted under default checking: exact matches compare
// compatibility-marked sides as the old adjustment left them (stripped).
// Strict checking gets no compatibility bit, so it keeps the error the
// old code produced there.

@objc protocol P {
  @preconcurrency var sendyHandler: @Sendable () -> Void { get set }
}

func modify(_ v: inout () -> Void) {
  v = {}
}

func testInoutAccess(_ grass: NSTouchGrass) {
  modify(&grass.exceptionHandler) // expected-strict-error {{converting non-Sendable function value to '() -> Void' may introduce data races}}
}

func testProtocolVarAccess(p: P) {
  modify(&p.sendyHandler) // expected-strict-error {{converting non-Sendable function value to '() -> Void' may introduce data races}}
}
