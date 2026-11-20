// RUN: rm -rf %t
// RUN: split-file %s %t
// RUN: %target-swift-frontend -I %t%{fs-sep}Inputs -emit-sil -verify %t%{fs-sep}test.swift -enable-experimental-feature Lifetimes -cxx-interoperability-mode=default -strict-memory-safety -diagnostic-style llvm
// RUN: %target-swift-frontend -I %t%{fs-sep}Inputs -emit-sil -verify %t%{fs-sep}escapes.swift -enable-experimental-feature Lifetimes -cxx-interoperability-mode=default -diagnostic-style llvm
// RUN: %target-swift-frontend -I %t%{fs-sep}Inputs -emit-silgen %t%{fs-sep}test.swift -enable-experimental-feature Lifetimes -cxx-interoperability-mode=default | %FileCheck %s

// REQUIRES: swift_feature_Lifetimes

// Constructors of a non-Escapable 'std::optional' copy the lifetime of the
// wrapped value, and the 'std::nullopt_t' tag carries none.
// CHECK: [clang std{{.*}}optional<View>.init] {{.*}} : $@convention(c) () -> @lifetime(immortal) @out
// CHECK: [clang std{{.*}}optional<View>.init] {{.*}} : $@convention(c) ({{.*}}nullopt_t) -> @lifetime(immortal) @out
// The constructor synthesized for 'CxxOptional' copies the wrapped value.
// CHECK: [clang std{{.*}}optional<View>.init] {{.*}} : $@convention(c) (@in_guaranteed View) -> @lifetime(copy 0) @out
// An Escapable optional has no dependencies.
// CHECK: [clang std{{.*}}optional<CInt>.init] {{.*}} : $@convention(c) (@in_guaranteed Int32) -> @out std{{.*}}optional<CInt>

// Unannotated 'operator*' and 'operator[]' returning a reference to a
// non-Escapable element are imported with addressors.
// CHECK: @{{.*}}6HolderV7pointeeSo4ViewVvlu : $@convention(method) (@in_guaranteed Holder) -> UnsafePointer<View>
// CHECK: @{{.*}}6HolderVySo4ViewVs5Int32Vcilu : $@convention(method) (Int32, @in_guaranteed Holder) -> UnsafePointer<View>

// 'pointee' projects the wrapped value out of the optional. 'CxxOptional'
// supports non-copyable wrapped values, so it reads 'pointee' with a coroutine.
// CHECK: @{{.*}}optionalView{{.*}}7pointee7WrappedQzvrTW : $@yield_once @convention(witness_method: CxxOptional) @substituted <τ_0_0, τ_0_1> (@in_guaranteed τ_0_0) -> @lifetime(borrow address_for_deps 0) @yields @in_guaranteed τ_0_1 for <std{{.*}}optional<View>, View>

//--- Inputs/module.modulemap
module Test {
  header "test.h"
  requires cplusplus
  export *
}

//--- Inputs/test.h
#include <optional>

#define SWIFT_NONESCAPABLE __attribute__((swift_attr("~Escapable")))

struct SWIFT_NONESCAPABLE View {
  const int *p;
};

inline View makeView(const int &x [[clang::lifetimebound]]) { return {&x}; }

using OptionalView = std::optional<View>;
using OptionalInt = std::optional<int>;

struct SWIFT_NONESCAPABLE UniqueView {
  const int *p = nullptr;
  UniqueView() = default;
  UniqueView(const UniqueView &) = delete;
  UniqueView(UniqueView &&) = default;
};

inline UniqueView makeUniqueView(const int &x [[clang::lifetimebound]]) {
  UniqueView v;
  v.p = &x;
  return v;
}

using OptionalUniqueView = std::optional<UniqueView>;

// Cannot be passed in registers, so an optional of it is address-only on every
// platform. UniqueView is only address-only with some ABIs, such as MSVC's.
struct SWIFT_NONESCAPABLE AddressOnlyUniqueView {
  const int *p = nullptr;
  AddressOnlyUniqueView() = default;
  AddressOnlyUniqueView(const AddressOnlyUniqueView &) = delete;
  AddressOnlyUniqueView(AddressOnlyUniqueView &&other) : p(other.p) {}
};

using OptionalAddressOnlyUniqueView = std::optional<AddressOnlyUniqueView>;

struct SWIFT_NONESCAPABLE Holder {
  View v;
  const View &operator*() const { return v; }
  const View &operator[](int) const { return v; }
};

// Inherited operators are called through synthesized forwarding methods, which
// need the same treatment as the operators they forward to. Some standard
// libraries declare the operators of 'std::optional' in a base class.
struct SWIFT_NONESCAPABLE DerivedHolder : Holder {};

struct SWIFT_NONESCAPABLE ViewIterator {
  const int *p;
  ViewIterator &operator++() { ++p; return *this; }
};

struct SWIFT_NONESCAPABLE DerivedViewIterator : ViewIterator {};

//--- test.swift
import Test
import CxxStdlib

func takeCxxOptional<T: CxxOptional & ~Escapable>(_ x: borrowing T) -> Bool
where T.Wrapped: ~Escapable {
  x.hasValue
}

@_lifetime(immortal)
func makeEmpty() -> OptionalView {
  OptionalView()
}

@_lifetime(immortal)
func makeNil() -> OptionalView {
  nil
}

@_lifetime(immortal)
func makeNullopt() -> OptionalView {
  OptionalView(std.nullopt)
}

@_lifetime(copy v)
func wrap(_ v: View) -> OptionalView {
  OptionalView(v)
}

@_lifetime(copy o)
func unwrap(_ o: borrowing OptionalView) -> View? {
  o.value
}

@_lifetime(copy o)
func toSwiftOptional(_ o: borrowing OptionalView) -> View? {
  Optional(fromCxx: o)
}

func hasValue(_ o: borrowing OptionalView) -> Bool {
  o.hasValue && takeCxxOptional(o)
}

@_lifetime(o: copy v)
func assign(_ o: inout OptionalView, _ v: View) {
  o.value = v
}

// An immortal optional can be replaced by one that depends on a value, and the
// other way around.
@_lifetime(copy v)
func reassignFromImmortal(_ v: View) -> OptionalView {
  var o = OptionalView(std.nullopt)
  o = OptionalView(v)
  return o
}

@_lifetime(immortal)
func reassignToImmortal(_ v: View) -> OptionalView {
  var o = OptionalView(v)
  o = OptionalView(std.nullopt)
  return o
}

@_lifetime(o: copy v)
func reassignInout(_ o: inout OptionalView, _ v: View) {
  o = makeNullopt()
  o = wrap(v)
}

@_lifetime(copy o)
func copyOptional(_ o: OptionalView) -> OptionalView {
  var copy = makeEmpty()
  copy = o
  return copy
}

func escapableOptionalIsUnchanged() -> OptionalInt {
  var o = OptionalInt(42)
  o.value = nil
  return o
}

// A wrapped value that is neither Copyable nor Escapable is consumed by the
// constructor, and the optional copies its lifetime.
func takeNoncopyableCxxOptional<T: CxxOptional & ~Copyable & ~Escapable>(
  _ x: borrowing T
) -> Bool where T.Wrapped: ~Copyable & ~Escapable {
  x.hasValue
}

@_lifetime(copy v)
func wrapUnique(_ v: consuming UniqueView) -> OptionalUniqueView {
  OptionalUniqueView(v)
}

@_lifetime(copy v)
func wrapUniqueGeneric<O: CxxOptional<UniqueView> & ~Copyable & ~Escapable>(
  _: O.Type, _ v: consuming UniqueView
) -> O {
  O(v)
}

@_lifetime(immortal)
func makeNilUnique() -> OptionalUniqueView {
  nil
}

func hasValueUnique(_ o: borrowing OptionalUniqueView) -> Bool {
  o.hasValue && takeNoncopyableCxxOptional(o)
}

// 'pointee' is read through an address projected out of the borrowed optional.
@_lifetime(copy v)
func wrapAddressOnlyUnique(_ v: consuming AddressOnlyUniqueView)
  -> OptionalAddressOnlyUniqueView {
  OptionalAddressOnlyUniqueView(v)
}

func hasValueAddressOnlyUnique(_ o: borrowing OptionalAddressOnlyUniqueView)
  -> Bool {
  o.hasValue && takeNoncopyableCxxOptional(o)
}

@_lifetime(borrow h)
func deref(_ h: borrowing Holder) -> View {
  h.pointee
}

@_lifetime(borrow h)
func subscripted(_ h: borrowing Holder) -> View {
  h[0]
}

@_lifetime(borrow h)
func derefInherited(_ h: borrowing DerivedHolder) -> View {
  h.pointee
}

@_lifetime(borrow h)
func subscriptedInherited(_ h: borrowing DerivedHolder) -> View {
  h[0]
}

// Not calling 'successor()' on the base type here: once the base has one, the
// derived type inherits it instead of getting its own.
@_lifetime(copy it)
func advanceInherited(_ it: borrowing DerivedViewIterator)
  -> DerivedViewIterator {
  it.successor()
}

//--- escapes.swift
import Test
import CxxStdlib

@_lifetime(immortal)
func escapesThroughInit() -> OptionalView {
  let x: Int32 = 42
  let v = makeView(x)
  return OptionalView(v)
  // expected-error @-1 {{lifetime-dependent value escapes its scope}}
  // expected-note @-4 {{it depends on the lifetime of variable 'x'}}
  // expected-note @-3 {{this use causes the lifetime-dependent value to escape}}
}

@_lifetime(immortal)
func escapesThroughNoncopyableInit() -> OptionalUniqueView {
  let x: Int32 = 42
  return OptionalUniqueView(makeUniqueView(x))
  // expected-error @-1 {{lifetime-dependent value escapes its scope}}
  // expected-note @-3 {{it depends on the lifetime of variable 'x'}}
  // expected-note @-3 {{this use causes the lifetime-dependent value to escape}}
}

@_lifetime(immortal)
func escapesThroughValue() -> View? {
  let x: Int32 = 42
  let o = OptionalView(makeView(x))
  return o.value
  // expected-error @-1 {{lifetime-dependent value escapes its scope}}
  // expected-note @-4 {{it depends on the lifetime of variable 'x'}}
  // expected-note @-3 {{this use causes the lifetime-dependent value to escape}}
}

@_lifetime(immortal)
func escapesThroughFromCxx() -> View? {
  let x: Int32 = 42
  let o = OptionalView(makeView(x))
  return Optional(fromCxx: o)
  // expected-error @-1 {{lifetime-dependent value escapes its scope}}
  // expected-note @-4 {{it depends on the lifetime of variable 'x'}}
  // expected-note @-3 {{this use causes the lifetime-dependent value to escape}}
}

// Reassigning an immortal optional gives it the lifetime of the new value.
@_lifetime(immortal)
func escapesThroughReassignment() -> OptionalView {
  var o = OptionalView(std.nullopt)
  // expected-error @-1 {{lifetime-dependent variable 'o' escapes its scope}}
  let x: Int32 = 42
  // expected-note @-1 {{it depends on the lifetime of variable 'x'}}
  o = OptionalView(makeView(x))
  return o
  // expected-note @-1 {{this use causes the lifetime-dependent value to escape}}
}

@_lifetime(o: copy o)
func escapesThroughValueSetter(_ o: inout OptionalView) {
  // expected-error @-1 {{lifetime-dependent variable 'o' escapes its scope}}
  let x: Int32 = 42
  // expected-note @-1 {{it depends on the lifetime of variable 'x'}}
  o.value = makeView(x)
} // expected-note {{this use causes the lifetime-dependent value to escape}}

@_lifetime(copy h)
func escapesThroughPointee(_ h: borrowing Holder) -> View {
  // expected-error @-1 {{lifetime-dependent variable 'h' escapes its scope}}
  // expected-note @-2 {{it depends on the lifetime of argument 'h'}}
  h.pointee
} // expected-note {{this use causes the lifetime-dependent value to escape}}
