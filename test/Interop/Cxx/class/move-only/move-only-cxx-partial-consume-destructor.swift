// RUN: rm -rf %t
// RUN: split-file %s %t
// RUN: %target-swift-emit-sil -sil-verify-all -I %t%{fs-sep}Inputs -cxx-interoperability-mode=default -enable-experimental-feature MoveOnlyPartialReinitialization %t%{fs-sep}test.swift -verify -verify-additional-file %t%{fs-sep}Inputs%{fs-sep}test.h

// REQUIRES: swift_feature_MoveOnlyPartialReinitialization

// Destroying a C++ object with a non-trivial destructor is not equivalent to
// destroying its fields, so its fields cannot be consumed individually.

//--- Inputs/module.modulemap
module Test {
  header "test.h"
  requires cplusplus
}

//--- Inputs/test.h
#pragma once

struct Inner {
  int *p;
  Inner();
  Inner(const Inner &) = delete;
  Inner(Inner &&o) : p(o.p) { o.p = nullptr; }
  ~Inner();
  int get() const { return *p; }
  void set(int v) { *p = v; }
};

struct __attribute__((swift_attr("@frozen"))) FrozenOuter {
  Inner a;
  Inner b;
  FrozenOuter() {}
  FrozenOuter(const FrozenOuter &) = delete;
  FrozenOuter(FrozenOuter &&) = default;
  ~FrozenOuter(); // expected-note 7 {{deinitializer declared here}}
  int sum() const { return a.get() + b.get(); }
};

struct NonFrozenOuter {
  Inner a;
  NonFrozenOuter() {}
  NonFrozenOuter(const NonFrozenOuter &) = delete;
  NonFrozenOuter(NonFrozenOuter &&) = default;
  ~NonFrozenOuter();
};

struct __attribute__((swift_attr("@frozen"))) FrozenImplicitDestructor { // expected-note {{deinitializer declared here}}
  Inner a;
  Inner b;
  FrozenImplicitDestructor() {}
  FrozenImplicitDestructor(const FrozenImplicitDestructor &) = delete;
  FrozenImplicitDestructor(FrozenImplicitDestructor &&) = default;
};

struct TrivialDestructorInner {
  int x;
  TrivialDestructorInner() : x(0) {}
  TrivialDestructorInner(const TrivialDestructorInner &) = delete;
  TrivialDestructorInner(TrivialDestructorInner &&o) : x(o.x) {}
};

struct __attribute__((swift_attr("@frozen"))) FrozenTrivialDestructor {
  TrivialDestructorInner a;
  TrivialDestructorInner b;
  FrozenTrivialDestructor() {}
  FrozenTrivialDestructor(const FrozenTrivialDestructor &) = delete;
  FrozenTrivialDestructor(FrozenTrivialDestructor &&o)
      : a(static_cast<TrivialDestructorInner &&>(o.a)),
        b(static_cast<TrivialDestructorInner &&>(o.b)) {}
};

struct Base {
  int x;
};

struct __attribute__((swift_attr("@frozen"))) FrozenDerived : Base {
  Inner a;
  FrozenDerived() {}
  FrozenDerived(const FrozenDerived &) = delete;
  FrozenDerived(FrozenDerived &&) = default;
  ~FrozenDerived(); // expected-note {{deinitializer declared here}}
};

//--- test.swift
import Test

func take(_ x: consuming Inner) {}
func take(_ x: consuming FrozenOuter) {}
func take(_ x: consuming TrivialDestructorInner) {}
func borrow(_ x: borrowing Inner) {}
func mutate(_ x: inout Inner) {}

func partialConsume(_ c: Bool) {
  let o = FrozenOuter()
  if c {
    take(o.a) // expected-error {{cannot partially consume 'o' when it has a deinitializer}}
  }
}

func partialConsumeBinding() {
  let o = FrozenOuter()
  let x = o.a // expected-error {{cannot partially consume 'o' when it has a deinitializer}}
  _ = x
}

func partialConsumeParam(_ o: consuming FrozenOuter) {
  take(o.b) // expected-error {{cannot partially consume 'o' when it has a deinitializer}}
}

func partialReinit() {
  var o = FrozenOuter()
  take(o)
  o.a = Inner() // expected-error {{cannot partially reinitialize 'o' when it has a deinitializer; only full reinitialization is allowed}}
}

extension FrozenOuter {
  consuming func takeA() -> Inner {
    return a // expected-error {{cannot partially consume 'self' when it has a deinitializer}}
  }
}

func nonFrozen(_ o: consuming NonFrozenOuter) {
  take(o.a) // expected-error {{cannot partially consume 'o' of non-frozen type 'NonFrozenOuter' imported from 'Test'}}
}

func implicitDestructor(_ o: consuming FrozenImplicitDestructor) {
  take(o.a) // expected-error {{cannot partially consume 'o' when it has a deinitializer}}
}

func derived(_ d: consuming FrozenDerived) {
  take(d.a) // expected-error {{cannot partially consume 'd' when it has a deinitializer}}
}

func trivialDestructor(_ o: consuming FrozenTrivialDestructor) {
  take(o.a)
  take(o.b)
}

struct Wrapper: ~Copyable {
  var outer: FrozenOuter
}

func wrapperWhole(_ w: consuming Wrapper) {
  take(w.outer)
}

func wrapperPartial(_ w: consuming Wrapper) {
  take(w.outer.a) // expected-error {{cannot partially consume 'w.outer' when it has a deinitializer}}
}

struct DeinitWrapper: ~Copyable {
  var outer: FrozenOuter
  deinit {
    take(outer)
  }
}

struct DeinitWrapperPartial: ~Copyable {
  var outer: FrozenOuter
  deinit {
    take(outer.a) // expected-error {{cannot partially consume 'self.outer' when it has a deinitializer}}
  }
}

func nonConsumingUses() {
  var o = FrozenOuter()
  borrow(o.a)
  _ = o.a.get()
  o.b.set(1)
  _ = o.sum()
  mutate(&o.a)
  o.b = Inner()
  take(o)
}
