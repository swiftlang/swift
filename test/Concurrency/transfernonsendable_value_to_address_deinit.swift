// RUN: %target-swift-frontend -emit-sil -swift-version 6 -enable-sil-opaque-values \
// RUN:   -enable-experimental-feature MutateAndConsumeInDeinit -parse-as-library -verify %s -o /dev/null
// RUN: %target-swift-frontend -emit-sil -swift-version 6 \
// RUN:   -enable-experimental-feature MutateAndConsumeInDeinit -parse-as-library -verify %s -o /dev/null
// RUN: %target-swift-frontend -emit-silgen -swift-version 6 -enable-sil-opaque-values \
// RUN:   -enable-experimental-feature MutateAndConsumeInDeinit -parse-as-library %s | %FileCheck %s

// REQUIRES: concurrency
// REQUIRES: swift_feature_MutateAndConsumeInDeinit

// With opaque values, a deinit writes an address-only `self` through a
// value_to_address of the argument, which region analysis sees because
// AddressLowering runs after it. The diagnostics match the compile without
// opaque values, where `self` is an address argument.

class NonSendable {}

func consumeSending(_ x: sending NonSendable) {}

func make<T>() -> T { fatalError() }

// CHECK-LABEL: sil hidden [ossa] [opaque] @{{.*}}WriteThenSendLocalVfD :
// CHECK:       bb0(%0 : @owned $WriteThenSendLocal<T>):
// CHECK-NEXT:    [[ADDR:%[0-9]+]] = value_to_address %0
// CHECK-NEXT:    [[MARK:%[0-9]+]] = mark_unresolved_non_copyable_value [consumable_and_assignable] [[ADDR]]
// CHECK-NEXT:    [[SELF:%[0-9]+]] = drop_deinit [[MARK]]
// CHECK:         [[ACCESS:%[0-9]+]] = begin_access [modify] [unknown] [[SELF]]
// CHECK-NEXT:    [[FIELD:%[0-9]+]] = struct_element_addr [[ACCESS]], #WriteThenSendLocal.ns
// CHECK-NEXT:    assign {{%[0-9]+}} to [[FIELD]]
// CHECK-LABEL: } // end sil function '{{.*}}WriteThenSendLocalVfD'
struct WriteThenSendLocal<T>: ~Copyable {
  var t: T
  var ns: NonSendable

  deinit {
    let x = NonSendable()
    ns = x
    consumeSending(x) // expected-error {{sending 'x' risks causing data races}}
    // expected-note @-1 {{'x' is passed as a 'sending' parameter; Uses in callee may race with code in the current isolation context}}
  }
}

struct WriteThenSendField<T>: ~Copyable {
  var t: T
  var ns: NonSendable

  deinit {
    ns = NonSendable()
    consumeSending(ns) // expected-error {{sending 'self.ns' risks causing data races}}
    // expected-note @-1 {{'self.ns' is passed as a 'sending' parameter; Uses in callee may race with code in the current isolation context}}
  }
}

struct SendThenWrite<T>: ~Copyable {
  var t: T
  var ns: NonSendable

  deinit {
    let x = NonSendable()
    consumeSending(x) // expected-error {{sending 'x' risks causing data races}}
    // expected-note @-1 {{'x' used after being passed as a 'sending' parameter; Later uses could race}}
    ns = x // expected-note {{access can happen concurrently}}
  }
}

struct SendFresh<T>: ~Copyable {
  var t: T
  var ns: NonSendable

  deinit {
    let x = NonSendable()
    ns = NonSendable()
    consumeSending(x)
  }
}

struct WriteReassignSend<T>: ~Copyable {
  var t: T
  var ns: NonSendable

  init(t: consuming T, ns: NonSendable) {
    self.t = t
    self.ns = ns
  }

  deinit {
    let x = NonSendable()
    ns = x
    self = WriteReassignSend(t: make(), ns: NonSendable())
    consumeSending(x) // expected-error {{sending 'x' risks causing data races}}
    // expected-note @-1 {{'x' is passed as a 'sending' parameter; Uses in callee may race with code in the current isolation context}}
  }
}

struct ReassignWithSend<T>: ~Copyable {
  var t: T
  var ns: NonSendable

  init(t: consuming T, ns: NonSendable) {
    self.t = t
    self.ns = ns
  }

  deinit {
    let x = NonSendable()
    self = ReassignWithSend(t: make(), ns: x)
    consumeSending(x) // expected-error {{sending 'x' risks causing data races}}
    // expected-note @-1 {{'x' is passed as a 'sending' parameter; Uses in callee may race with code in the current isolation context}}
  }
}
