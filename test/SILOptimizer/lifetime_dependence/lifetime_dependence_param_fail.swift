// RUN: %target-swift-frontend %s -emit-sil \
// RUN:   -o /dev/null \
// RUN:   -verify \
// RUN:   -sil-verify-all \
// RUN:   -module-name test \
// RUN:   -enable-experimental-feature Lifetimes

// REQUIRES: swift_feature_Lifetimes

struct BV : ~Escapable {
  let p: UnsafeRawPointer
  let c: Int

  @_lifetime(borrow p)
  init(_ p: UnsafeRawPointer, _ c: Int) {
    self.p = p
    self.c = c
  }
}

struct NC : ~Copyable {
  let p: UnsafeRawPointer
  let c: Int

  func withBV<ResultType>(_ body: (BV) throws -> ResultType) rethrows
    -> ResultType {
    try body(BV(p, c))
  }
}

@_nonescapable
struct NE {
  var bv: BV

  @_lifetime(copy bv)
  init(_ bv: consuming BV) {
    self.bv = bv
  }
}

@_lifetime(other: copy bv)
func bv_assign_inout_copy(bv: BV, other: inout BV) {
  other = bv // OK
}

@_lifetime(other: borrow bv)
func bv_assign_inout_borrow(bv: BV, other: inout BV) {
  other = bv
}

@_lifetime(bv: copy bv)
@_lifetime(other: copy bv)
func bvmut_assign_inout(bv: inout BV, other: inout BV) {
  other = bv
}

@_lifetime(other: copy bv)
func bvcons_assign_inout(bv: consuming BV, other: inout BV) {
  other = bv
}

@_lifetime(other: copy bv)
func bv_assign_field(bv: BV, other: inout NE) {
  other.bv = bv
}

@_lifetime(bv: copy bv)
@_lifetime(other: copy bv)
func bvmut_assign_field(bv: inout BV, other: inout NE) {
  other.bv = bv
}

@_lifetime(other: copy bv)
func bvcons_assign_field(bv: consuming BV, other: inout NE) {
  other.bv = bv
}

func bv_capture_escape(bv: BV) -> ()->Int { // expected-error{{lifetime-dependent variable 'bv' escapes its scope}}
  // expected-note @-1 {{it depends on the lifetime of argument 'bv'}}
  return { bv.c } // expected-note {{this use causes the lifetime-dependent value to escape}}
}

// FIXME: Our debug locations on closure captures are incorrect.
// FIXME: We return two errors: one for the caller, and one for the closure.
func bvcons_capture_escape(bv: consuming BV) -> ()->Int { // expected-error *{{lifetime-dependent variable 'bv' escapes its scope}}
  // expected-note @-1 *{{it depends on the lifetime of argument 'bv'}}
  // expected-note @-2 *{{this use causes the lifetime-dependent value to escape}}
  return { bv.c }
}

func bv_capture_escapelet(bv: BV) -> ()->Int { // expected-error{{lifetime-dependent variable 'bv' escapes its scope}}
  // expected-note @-1 {{it depends on the lifetime of argument 'bv'}}
  let closure = { bv.c } // expected-note {{this use causes the lifetime-dependent value to escape}}
  return closure
}

// FIXME: Our debug locations on closure captures are incorrect.
// FIXME: We return two errors: one for the caller, and one for the closure.
func bvcons_capture_escapelet(bv: consuming BV) -> ()->Int { // expected-error *{{lifetime-dependent variable 'bv' escapes its scope}}
  // expected-note @-1 *{{it depends on the lifetime of argument 'bv'}}
  // expected-note @-2 *{{this use causes the lifetime-dependent value to escape}}
  let closure = { bv.c }
  return closure
}

// Higher-Order Function Tests

@_lifetime(other: copy bv)
func take_assign_inout_copy(bv: BV, other: inout BV, f: @_lifetime(other: copy bv) (_ bv: BV, _ other: inout BV) -> ()) {
  f(bv, &other) // OK
}

@_lifetime(other: borrow bv)
func take_assign_inout_borrow(bv: BV, other: inout BV, f: @_lifetime(other: borrow bv) (_ bv: BV, _ other: inout BV) -> ()) {
  f(bv, &other) // OK
}

@_lifetime(bv: copy bv)
@_lifetime(other: copy bv)
func take_bvmut_assign_inout(bv: inout BV, other: inout BV,
                             f: @_lifetime(bv: copy bv) @_lifetime(other: copy bv)
                               (_ bv: inout BV, _ other: inout BV) -> ()) {
  f(&bv, &other) // OK
}

struct NE2: ~Escapable {
  let p: UnsafeRawPointer?
}

func getLocalPointer() -> UnsafeRawPointer? {
  return nil
}

@_lifetime(oNE: copy ne)
func succeed_transfer_ne(ne: consuming NE2, oNE: inout NE2, f: (NE2) -> NE2) {
  oNE = f(ne) // OK
}

func fail_smuggle_ne(oNE: inout NE2, f: (NE2) -> NE2) {
  // expected-error @-1 {{lifetime-dependent variable 'oNE' escapes its scope}}
  let ne = NE2(p: getLocalPointer())
  // expected-note @-1 {{it depends on the lifetime of this parent value}}
  oNE = f(ne)
  // expected-note @+1 {{this use causes the lifetime-dependent value to escape}}
}

@_lifetime(copy body)
func copyClosureNE2(body: () -> NE2) -> NE2 {
  body()
}

@_lifetime(borrow body)
func borrowClosureNE2(body: () -> NE2) -> NE2 {
  body()
}
// RUN: %target-swift-frontend -enable-sil-opaque-values %s -emit-sil -o /dev/null -verify -sil-verify-all -module-name test -enable-experimental-feature Lifetimes
