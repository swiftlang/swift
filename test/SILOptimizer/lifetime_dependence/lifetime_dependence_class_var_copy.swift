// RUN: %target-swift-frontend %s -emit-sil \
// RUN:   -o /dev/null \
// RUN:   -verify \
// RUN:   -sil-verify-all \
// RUN:   -module-name test \
// RUN:   -enable-experimental-feature Lifetimes

// RUN: %target-swift-frontend %s -emit-sil -O \
// RUN:   -o /dev/null \
// RUN:   -verify \
// RUN:   -sil-verify-all \
// RUN:   -module-name test \
// RUN:   -enable-experimental-feature Lifetimes

// REQUIRES: swift_feature_Lifetimes

// rdar://191300779 (https://github.com/swiftlang/swift/issues/93712)
//
// A borrow dependence on a class `var` property depends on the copy loaded within the property's access scope, not on
// the access itself. The access may be nested in the borrow scope of a temporary reference that has already ended.

struct Thing: ~Escapable {
  var p: Int
  @_lifetime(immortal) init() { p = 0 }
}

final class C {
  var next: C? = nil
  var span: Thing {
    @_lifetime(borrow self) get { _overrideLifetime(Thing(), borrowing: self) }
  }
}

final class D {
  var c: C = C()
  let lc: C = C()
}

final class E {
  var d: D = D()
  let ld: D = D()
}

struct Holder {
  var c: C
  var normalSpan: Thing {
    @_lifetime(borrow self) get { _overrideLifetime(Thing(), borrowing: self) }
  }
  var throwingSpan: Thing {
    @_lifetime(borrow self) get throws { _overrideLifetime(Thing(), borrowing: self) }
  }
}

// Unwrapping `h` or `iuo` consumes the loaded copy with a switch_enum. The dependence is on its payload.
final class G {
  var h: Holder? = nil
  var iuo: Holder! = nil
}

// rdar://193136366: A borrow dependence on a ~Copyable class `var` property depends on the property's access, which
// LifetimeDependenceScopeFixup extends over the dependent uses. The move-only checker confines the borrow of the
// property, even one that SILGen emits as a load [copy], to that access.
struct NCBuffer: ~Copyable {
  var x: Int = 0
  var c: C = C()
  var span: Thing {
    @_lifetime(borrow self) get { _overrideLifetime(Thing(), borrowing: self) }
  }
  @_lifetime(borrow self)
  func view() -> Thing { _overrideLifetime(Thing(), borrowing: self) }
}

extension Thing {
  func withP(_ body: (Int) -> ()) { body(p) }
}

final class NCRef {
  var buffer = NCBuffer()
  let letBuffer = NCBuffer()
}

final class NCRefHolder {
  var ref: NCRef = NCRef()
}

@available(SwiftStdlib 6.2, *)
final class ArrayRef {
  var array: [Int] = [1]
  var inline: InlineArray<2, Int> = [1, 2]
}

func use(_ t: borrowing Thing) {}
func f(_ s: Optional<Thing>) {}
func makeD() -> D { D() }

// --- Accepted: LifetimeDependenceScopeFixup extends the loaded copy over the dependent uses. ---

func argVar(_ d: D) {
  f(d.c.span)
}

func argVarLocal(_ d: D) {
  let t = d.c.span
  use(t)
}

func letThenVar(_ e: E) {
  use(e.ld.c.span)
}

func letThenVarLocal(_ e: E) {
  let t = e.ld.c.span
  use(t)
}

func varThenVar(_ e: E) {
  use(e.d.c.span)
}

func callResultThenVar() {
  use(makeD().c.span)
}

func localVarThenVar(_ d: D) {
  var x = d
  x = D()
  use(x.c.span)
}

func optionalVarForce(_ g: G) {
  use(g.h!.normalSpan)
}

func iuoVarLocal(_ g: G) {
  let t = g.iuo.normalSpan
  use(t)
}

func iuoVarThrows(_ g: G) throws {
  use(try g.iuo.throwingSpan)
}

// rdar://193136366: SILGen emits a load_borrow for a getter.
func noncopyableVarGetter(_ ref: NCRef) {
  use(ref.buffer.span)
}

func noncopyableVarThenVarGetter(_ h: NCRefHolder) {
  use(h.ref.buffer.span)
}

// rdar://193136366: SILGen emits a load [copy] for a method.
func noncopyableVarLocal(_ ref: NCRef) {
  let t = ref.buffer.view()
  use(t)
}

func noncopyableVarClosure(_ ref: NCRef) {
  ref.buffer.view().withP { _ in }
}

func noncopyableLet(_ ref: NCRef) {
  let t = ref.letBuffer.view()
  use(t)
}

func noncopyableVarThenVar(_ h: NCRefHolder) {
  let t = h.ref.buffer.view()
  use(t)
}

// Unwrapping first keeps the dependent use inside the accesses.
func noncopyableIfLetThenVar(_ h: NCRefHolder?) {
  if let h {
    f(h.ref.buffer.view())
  }
}

// The copyable field `c` is copied out of the ~Copyable property.
func noncopyableVarCopyableField(_ ref: NCRef) {
  let t = ref.buffer.c.span
  use(t)
}

// The extended access does not conflict with a read.
func noncopyableReadWhileDependent(_ ref: NCRef) -> Int {
  let t = ref.buffer.view()
  let x = ref.buffer.x
  use(t)
  return x
}

// An inout dependence on a copyable class `var` property extends its modify access over the dependent uses.
@available(SwiftStdlib 6.2, *)
func mutableSpanVar(_ ref: ArrayRef) {
  var span = ref.array.mutableSpan
  span[0] = 1
}

@available(SwiftStdlib 6.2, *)
func mutableSpanAddressableVar(_ ref: ArrayRef) {
  var span = ref.inline.mutableSpan
  span[0] = 1
}

// --- Rejected: the copy cannot be extended past the merge of the optional chain. ---

func optionalThenVar(_ d: D?) {
  f(d?.c.span) // expected-error {{lifetime-dependent value escapes its scope}}
  // expected-note @-1 {{it depends on this scoped access to variable 'c'}}
  // expected-note @-2 {{this use of the lifetime-dependent value is out of scope}}
}

func optionalChain(_ x: C?) {
  f(x?.next?.span) // expected-error {{lifetime-dependent value escapes its scope}}
  // expected-note @-1 {{it depends on this scoped access to variable 'next'}}
  // expected-note @-2 {{this use of the lifetime-dependent value is out of scope}}
}

func classPropChain(_ h: C) {
  f(h.next?.next?.span) // expected-error {{lifetime-dependent value escapes its scope}}
  // expected-note @-1 {{it depends on this scoped access to variable 'next'}}
  // expected-note @-2 {{this use of the lifetime-dependent value is out of scope}}
}

// rdar://193136366
//
// Supporting this case requires dynamic "access tokenization" to extend access beyond a merge.
// e.g. %token = create_access_token %access
func noncopyableOptionalThenVar(_ h: NCRefHolder?) {
  f(h?.ref.buffer.view()) // expected-error {{lifetime-dependent value escapes its scope}}
  // expected-note @-1 {{it depends on this scoped access to variable 'buffer'}}
  // expected-note @-2 {{this use of the lifetime-dependent value is out of scope}}
}

func optionalVarChain(_ g: G) {
  f(g.h?.normalSpan) // expected-error {{lifetime-dependent value escapes its scope}}
  // expected-note @-1 {{it depends on this scoped access to variable 'h'}}
  // expected-note @-2 {{this use of the lifetime-dependent value is out of scope}}
}

// --- Rejected: the extended access conflicts with a modification of the property. ---

// rdar://193136366
func noncopyableReassignWhileDependent(_ ref: NCRef) {
  let t = ref.buffer.view() // expected-note {{conflicting access is here}}
  ref.buffer = NCBuffer()
  // expected-error @-1 {{overlapping accesses to 'buffer', but modification requires exclusive access}}
  use(t)
}

func noncopyableModifyWhileDependent(_ ref: NCRef) {
  let t = ref.buffer.view() // expected-note {{conflicting access is here}}
  ref.buffer.x += 1
  // expected-error @-1 {{overlapping accesses to 'buffer', but modification requires exclusive access}}
  use(t)
}

@available(SwiftStdlib 6.2, *)
func mutableSpanReadWhileDependent(_ ref: ArrayRef) {
  var span = ref.array.mutableSpan
  // expected-error @-1 {{overlapping accesses to 'array', but modification requires exclusive access}}
  span[0] = ref.array.count // expected-note {{conflicting access is here}}
}

@available(SwiftStdlib 6.2, *)
func mutableSpanReassignWhileDependent(_ ref: ArrayRef) {
  var span = ref.array.mutableSpan
  // expected-error @-1 {{overlapping accesses to 'array', but modification requires exclusive access}}
  ref.array = [] // expected-note {{conflicting access is here}}
  span[0] = 1
}

// --- Rejected: the access cannot be extended into the caller. ---

// rdar://193136366
@_lifetime(borrow ref)
func noncopyableReturnVar(_ ref: NCRef) -> Thing {
  ref.buffer.view() // expected-error {{lifetime-dependent value escapes its scope}}
  // expected-note @-1 {{it depends on this scoped access to variable 'buffer'}}
} // expected-note {{this use causes the lifetime-dependent value to escape}}

@available(SwiftStdlib 6.2, *)
@_lifetime(borrow ref)
func mutableSpanReturnVar(_ ref: ArrayRef) -> MutableSpan<Int> {
  ref.array.mutableSpan // expected-error {{lifetime-dependent value escapes its scope}}
  // expected-note @-1 {{it depends on this scoped access to variable 'array'}}
} // expected-note {{this use causes the lifetime-dependent value to escape}}
// RUN: %target-swift-frontend -enable-sil-opaque-values %s -emit-sil -o /dev/null -verify -sil-verify-all -module-name test -enable-experimental-feature Lifetimes
// RUN: %target-swift-frontend -enable-sil-opaque-values %s -emit-sil -O -o /dev/null -verify -sil-verify-all -module-name test -enable-experimental-feature Lifetimes
