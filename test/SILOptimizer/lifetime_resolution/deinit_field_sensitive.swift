// RUN: %target-swift-frontend -emit-sil -enable-lifetime-resolution -enable-experimental-feature MutateAndConsumeInDeinit -verify %s -o /dev/null
//
// REQUIRES: swift_feature_MutateAndConsumeInDeinit
// 
// A value with active `deinit` must be in a fully-initialized state at points
// where the `deinit` runs implicitly. However, we can allow for partial
// consumption as long as the consumed fields are reinitialized before the
// value is destroyed.

class O {}

struct C { var o = O() }
struct NC: ~Copyable { var o = O() }

@_silgen_name("opaque") func doStuff()
@_silgen_name("consume") func con<T: ~Copyable>(_: consuming T) // expected-note* {{}}
@_silgen_name("borrow") func bor<T: ~Copyable>(_: borrowing T)

struct HasDeinit: ~Copyable {
	deinit { doStuff() }

	var a: NC
	var b: NC
}

func partial_consume_without_reinit(x: consuming HasDeinit) { // expected-error{{'x' has a 'deinit', so its members cannot be consumed from without being reinitialized}}
	con(x.a)
}

func partial_consume_then_reinit(x: consuming HasDeinit) {
	con(x.a)
	x.a = NC()
	// OK
}

struct HasHasDeinit: ~Copyable {
  var c: HasDeinit
  var d: HasDeinit
}

func nested_partial_consume_incl_deinit_without_reinit(x: consuming HasHasDeinit) {
  con(x.c)
  // OK to partially consume type with deinit as a whole
}

func nested_partial_consume_without_reinit(x: consuming HasHasDeinit) { // expected-error{{'x.c' has a 'deinit', so its members cannot be consumed from without being reinitialized}}
  con(x.c.a)
}

// In cases where `self` has its `deinit` disabled, such as in the body of
// `deinit` itself, or a consuming method that uses `discard self`, partial
// consumption without reinitialization is possible. The fields that are
// initialized at the point of cleanup get individually destroyed.

struct HasPartialConsumptionInDeinit: ~Copyable {
	deinit {
		con(self.a)
		// OK
	}
	var a: NC
	var b: NC
}

// Borrowing uses of `self` are allowed in `deinit` despite the value's
// destructor being disabled, so long as the rest of the value is intact.
struct BorrowingUseInDeinit: ~Copyable {
	var a: NC
	var b: NC
  deinit {
    bor(self)
    // OK
  }
}

struct BorrowingUseAfterReinitInDeinit: ~Copyable {
	var a: NC
	var b: NC
  deinit {
    con(self.a)
    self.a = NC()
    bor(self)
    // OK
  }
}

// Borrowing when fields are consumed out of the value is not allowed.
struct BorrowingUseAfterPartialConsumeInDeinit: ~Copyable {
	var a: NC
	var b: NC
  deinit { // expected-note{{declared here}}
    con(self.a) // expected-note{{partially consumed here}}
    bor(self) // expected-error{{cannot use 'self' after partial consume}}
  }
}

// Leaving a value in a dynamically-initialized state with a deinit is not
// supported.
func partial_consume_with_dynamic_reinit(x: consuming HasDeinit, condition: Bool) { // expected-error{{'x' has a 'deinit', so its members cannot be consumed from without being reinitialized}}
  if condition {
  	con(x.a)
  }
  
  if condition {
    x.a = NC()
  }
}

/* TODO: tests with nontrivial `discard self` */
// RUN: %target-swift-frontend -enable-sil-opaque-values -emit-sil -enable-lifetime-resolution -enable-experimental-feature MutateAndConsumeInDeinit -verify %s -o /dev/null
