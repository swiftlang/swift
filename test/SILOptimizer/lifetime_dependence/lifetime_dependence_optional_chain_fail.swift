// RUN: %target-swift-frontend %s -emit-sil \
// RUN:   -o /dev/null \
// RUN:   -verify \
// RUN:   -sil-verify-all \
// RUN:   -strict-memory-safety \
// RUN:   -module-name test \
// RUN:   -enable-experimental-feature Lifetimes \
// RUN:   -enable-experimental-feature AddressableTypes

// REQUIRES: swift_feature_Lifetimes
// REQUIRES: swift_feature_AddressableTypes

// Rejected forms of Optional chains with a non-Escapable result.

struct View: ~Escapable {
  var p: Int

  @_lifetime(borrow base)
  init(_ base: borrowing Base) { p = 0 }

  @_lifetime(&base)
  init(mutating base: inout Base) { p = 0 }

  @_lifetime(borrow base)
  init(_ base: borrowing NoncopyableBase) { p = 0 }

  @_lifetime(borrow base)
  init(_ base: borrowing TrivialBase) { p = 0 }

  @_lifetime(immortal)
  init() { p = 0 }

  @_lifetime(copy self)
  borrowing func same(_ n: Int) -> View { copy self }
}

struct ConsumingBase: ~Copyable {
  var id: String

  var consumedView: View {
    @_lifetime(immortal)
    consuming get { View() }
  }
}

@_addressableForDependencies
struct ConsumingCopyableBase {
  var id: String

  var consumedView: View {
    @_lifetime(immortal)
    consuming get { View() }
  }

  subscript(i: Int) -> View {
    @_lifetime(immortal)
    consuming get { View() }
  }
}

struct ConsumingCopyableHolder {
  var base: ConsumingCopyableBase?
  var field: ConsumingCopyableBase
}

@_addressableForDependencies
struct TrivialBase {
  var x: Int

  var view: View {
    @_lifetime(borrow self)
    borrowing get { View(self) }
  }
}

@_addressableForDependencies
struct Base {
  var id: String

  @_lifetime(&self)
  mutating func makeMutableView() -> View { View(mutating: &self) }

  @_lifetime(borrow self)
  borrowing func makeView(_ n: Int) -> View { View(self) }

  var view: View {
    @_lifetime(borrow self)
    borrowing get { View(self) }
  }

  subscript(i: Int) -> View {
    @_lifetime(borrow self)
    borrowing get { View(self) }
  }
}

@_addressableForDependencies
struct NoncopyableBase: ~Copyable {
  var id: String

  var view: View {
    @_lifetime(borrow self)
    borrowing get { View(self) }
  }
}

final class Holder {
  var base: Base? = nil
}

struct Computed {
  var stored: Base?
  var computed: Base? { stored }
}

struct Yielded {
  var stored: Base?
  var inner: Base? {
    _read { yield stored }
  }
}

var global: Base? = nil

struct GlobalOuter {
  var inner: Base?
}

var globalOuter = GlobalOuter()

struct Wrapper {
  var holder: Holder
}

struct ComputedBaseHolder {
  var stored: Base
  var computed: Base { stored }
}

final class ClassBaseHolder {
  var base = Base(id: "")
}

struct ClassBaseHolderWrapper {
  var holder: ClassBaseHolder
}

final class ClassLetHolder {
  let base: Base? = nil // expected-note {{it depends on the lifetime of variable 'base'}}
}

struct ClassLetWrapper {
  var holder: ClassLetHolder
}

func f(_ s: View?) {}

func make() -> Base? { Base(id: "") }

func makeHolder() -> ClassLetHolder { ClassLetHolder() }

// The base is a temporary, to be destroyed after the chain.
func temporary() {
  f(make()?.view) // expected-error {{lifetime-dependent value escapes its scope}}
  // expected-note @-1 {{it depends on the lifetime of this parent value}}
  // expected-note @-2 {{this use of the lifetime-dependent value is out of scope}}
}

// The access to the stored property begins inside the chain.
func classHop(_ w: Wrapper?) {
  f(w?.holder.base?.view) // expected-error {{lifetime-dependent value escapes its scope}}
  // expected-note @-1 {{it depends on this scoped access to variable 'base'}}
  // expected-note @-2 {{this use of the lifetime-dependent value is out of scope}}
}

// The access to class storage ends before the view is used.
func classProperty(_ h: Holder) {
  f(h.base?.view) // expected-error {{lifetime-dependent value escapes its scope}}
  // expected-note @-1 {{it depends on this scoped access to variable 'base'}}
  // expected-note @-2 {{this use of the lifetime-dependent value is out of scope}}
}

func globalOperand() {
  f(global?.view) // expected-error {{lifetime-dependent value escapes its scope}}
  // expected-note @-1 {{it depends on this scoped access to variable 'global'}}
  // expected-note @-2 {{this use of the lifetime-dependent value is out of scope}}
}

func globalMember() {
  f(globalOuter.inner?.view) // expected-error {{lifetime-dependent value escapes its scope}}
  // expected-note @-1 {{it depends on this scoped access to variable 'globalOuter'}}
  // expected-note @-2 {{this use of the lifetime-dependent value is out of scope}}
}

// A computed property produces a temporary value.
func computedOperand(_ c: Computed) {
  f(c.computed?.view) // expected-error {{lifetime-dependent value escapes its scope}}
  // expected-note @-1 {{it depends on the lifetime of this parent value}}
  // expected-note @-2 {{this use of the lifetime-dependent value is out of scope}}
}

func computedMember(_ c: Computed?) {
  f(c?.computed?.view) // expected-error {{lifetime-dependent value escapes its scope}}
  // expected-note @-1 {{it depends on the lifetime of this parent value}}
  // expected-note @-2 {{this use of the lifetime-dependent value is out of scope}}
}

// A computed property after the binding produces a temporary value.
func computedAfterBinding(_ c: ComputedBaseHolder?) {
  f(c?.computed.view) // expected-error {{lifetime-dependent value escapes its scope}}
  // expected-note @-1 {{it depends on the lifetime of this parent value}}
  // expected-note @-2 {{this use of the lifetime-dependent value is out of scope}}
}

// The access to class storage ends before the view is used.
func classPropertyAfterBinding(_ w: ClassBaseHolderWrapper?) {
  f(w?.holder.base.view) // expected-error {{lifetime-dependent value escapes its scope}}
  // expected-note @-1 {{it depends on this scoped access to variable 'base'}}
  // expected-note @-2 {{this use of the lifetime-dependent value is out of scope}}
}

// The value of a parenthesized chain is a temporary.
func parenthesizedChain(_ o: GlobalOuter?) { // expected-note {{it depends on the lifetime of this parent value}}
  f((o?.inner)?.view) // expected-error {{lifetime-dependent value escapes its scope}}
  // expected-note @-1 {{this use of the lifetime-dependent value is out of scope}}
}

func yieldedOperand(_ y: Yielded) {
  f(y.inner?.view) // expected-error {{lifetime-dependent value escapes its scope}}
  // expected-note @-1 {{it depends on the lifetime of this parent value}}
  // expected-note @-2 {{this use of the lifetime-dependent value is out of scope}}
}

// The view holds a read access to the base.
func noncopyableConsume(_ b: consuming NoncopyableBase?) {
  let v = b?.view // expected-note {{conflicting access is here}}
  _ = consume b // expected-error {{overlapping accesses to 'b', but modification requires exclusive access}}
  f(v)
}

func noncopyableConsumeBorrowing(_ b: borrowing NoncopyableBase?) { // expected-error {{'b' is borrowed and cannot be consumed}}
  let v = b?.view
  _ = consume b // expected-note {{consumed here}}
  f(v)
}

// The view holds a read access to the base.
func noncopyableOverlap(_ b: inout NoncopyableBase?) {
  g(b?.view, &b) // expected-error {{overlapping accesses to 'b', but modification requires exclusive access}}
  // expected-note @-1 {{conflicting access is here}}
}

func g(_ v: borrowing View?, _ b: inout NoncopyableBase?) {}

// An optional class reference is a temporary copy.
func classLetOptionalBase(_ h: ClassLetHolder?) { // expected-note {{it depends on the lifetime of argument 'h'}}
  f(h?.base?.view) // expected-error {{lifetime-dependent value escapes its scope}}
  // expected-note @-1 {{this use of the lifetime-dependent value is out of scope}}
}

// The class reference is stored inside the optional chain's base.
func classLetHop(_ w: ClassLetWrapper?) { // expected-note {{it depends on the lifetime of argument 'w'}}
  f(w?.holder.base?.view) // expected-error {{lifetime-dependent value escapes its scope}}
  // expected-note @-1 {{this use of the lifetime-dependent value is out of scope}}
}

// A class reference returned by a call is a temporary.
func classLetTemporary() {
  f(makeHolder().base?.view) // expected-error {{lifetime-dependent value escapes its scope}}
  // expected-note @-1 {{this use of the lifetime-dependent value is out of scope}}
}

// The view holds a read access to the variable that holds the class reference.
func classLetReassigned() {
  var h = ClassLetHolder()
  let v = h.base?.view // expected-note {{conflicting access is here}}
  h = ClassLetHolder() // expected-error {{overlapping accesses to 'h', but modification requires exclusive access}}
  f(v)
}

// A mutating method in the chain holds a modify access to the base.
func mutatingConflict(_ b: inout Base?) {
  let v = b?.makeMutableView() // expected-error {{overlapping accesses to 'b', but modification requires exclusive access}}
  _ = b?.id // expected-note {{conflicting access is here}}
  f(v)
}

func mutateBase(_ b: inout Base?) -> Int { 0 }

// The chain holds a read access to the base while its arguments are evaluated.
func argumentConflict(_ b: inout Base?) {
  f(b?.makeView(mutateBase(&b))) // expected-error {{overlapping accesses to 'b', but modification requires exclusive access}}
  // expected-note @-1 {{conflicting access is here}}
}

// A result that depends on the base holds a read access to it.
func subscriptArgumentConflict(_ b: inout Base?) {
  f(b?[mutateBase(&b)]) // expected-error {{overlapping accesses to 'b', but modification requires exclusive access}}
  // expected-note @-1 {{conflicting access is here}}
}

func copiedDependenceArgumentConflict(_ b: inout Base?) {
  f(b?.view.same(mutateBase(&b))) // expected-error {{overlapping accesses to 'b', but modification requires exclusive access}}
  // expected-note @-1 {{conflicting access is here}}
}

// A parenthesized argument is borrowed in place.
func parenthesizedConflict(_ b: inout Base) {
  let v = View((b)) // expected-note {{conflicting access is here}}
  b.id = "" // expected-error {{overlapping accesses to 'b.id', but modification requires exclusive access}}
  f(v)
}

// A variable wrapped in `try` is borrowed in place.
func tryConflict(_ b: inout Base) throws {
  let v = (try b).view // expected-warning {{no calls to throwing functions occur within 'try' expression}}
  // expected-note @-1 {{conflicting access is here}}
  b.id = "" // expected-error {{overlapping accesses to 'b.id', but modification requires exclusive access}}
  f(v)
}

// The view holds a read access to the base.
func consumeWhileViewLive() {
  var b: Base? = nil
  b = Base(id: "")
  let v = b?.view // expected-note {{conflicting access is here}}
  _ = consume b // expected-error {{overlapping accesses to 'b', but modification requires exclusive access}}
  f(v)
}

func makeTrivial() -> TrivialBase? { TrivialBase(x: 0) }

// A trivial `let` base is borrowed in place for as long as the `let` is in
// scope.
func trivialLetEscapes(_ c: Bool) {
  var v: View? // expected-error {{lifetime-dependent variable 'v' escapes its scope}}
  if c {
    let a = makeTrivial() // expected-note {{it depends on the lifetime of variable 'a'}}
    v = a?.view
  }
  f(v) // expected-note {{this use of the lifetime-dependent value is out of scope}}
}

func trivialLetEscapesNonOptional(_ c: Bool) {
  var v: View? // expected-error {{lifetime-dependent variable 'v' escapes its scope}}
  if c {
    let a = TrivialBase(x: 0) // expected-note {{it depends on the lifetime of variable 'a'}}
    v = a.view
  }
  f(v) // expected-note {{this use of the lifetime-dependent value is out of scope}}
}

func consumingGetterBorrowing(_ b: borrowing ConsumingBase?) { // expected-error {{'b' is borrowed and cannot be consumed}}
  f(b?.consumedView) // expected-note {{consumed here}}
}

func consumingGetterBorrowingCopyable(_ b: borrowing ConsumingCopyableBase?) { // expected-error {{'b' is borrowed and cannot be consumed}}
  f(b?.consumedView) // expected-note {{consumed here}}
}

func consumingSubscriptBorrowingCopyable(_ b: borrowing ConsumingCopyableBase?) { // expected-error {{'b' is borrowed and cannot be consumed}}
  f(b?[0]) // expected-note {{consumed here}}
}

func consumingFieldBorrowingCopyable(_ h: borrowing ConsumingCopyableHolder?) { // expected-error {{'h' is borrowed and cannot be consumed}}
  f(h?.field.consumedView) // expected-note {{consumed here}}
}

func consumingTwoLevelBorrowingCopyable(_ h: borrowing ConsumingCopyableHolder?) { // expected-error {{'h' is borrowed and cannot be consumed}}
  f(h?.base?.consumedView) // expected-note {{consumed here}}
}
