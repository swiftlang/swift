// RUN: %target-swift-frontend %s -emit-sil \
// RUN:   -o /dev/null \
// RUN:   -verify \
// RUN:   -sil-verify-all \
// RUN:   -strict-memory-safety \
// RUN:   -module-name test \
// RUN:   -enable-experimental-feature Lifetimes \
// RUN:   -enable-experimental-feature AddressableTypes

// RUN: %target-swift-frontend %s -emit-sil \
// RUN:   -o /dev/null \
// RUN:   -verify \
// RUN:   -sil-verify-all \
// RUN:   -strict-memory-safety \
// RUN:   -module-name test \
// RUN:   -enable-lifetime-resolution \
// RUN:   -D LIFETIME_RESOLUTION \
// RUN:   -enable-experimental-feature Lifetimes \
// RUN:   -enable-experimental-feature AddressableTypes

// RUN: %target-swift-frontend %s -emit-sil \
// RUN:   -o /dev/null \
// RUN:   -verify \
// RUN:   -sil-verify-all \
// RUN:   -strict-memory-safety \
// RUN:   -module-name test \
// RUN:   -parse-as-library \
// RUN:   -enable-experimental-feature Lifetimes \
// RUN:   -enable-experimental-feature AddressableTypes

// REQUIRES: swift_feature_Lifetimes
// REQUIRES: swift_feature_AddressableTypes

// An optional chain whose result is non-Escapable can depend on the chain's
// base, as `f(s.utf8Span)` depends on the base `s: String`.

struct View: ~Escapable {
  var p: Int

  @_lifetime(immortal)
  init() { p = 0 }

  @_lifetime(borrow base)
  init(_ base: borrowing Base) { p = 0 }

  @_lifetime(&base)
  init(mutating base: inout Base) { p = 0 }

  @_lifetime(borrow base)
  init(_ base: borrowing NoncopyableBase) { p = 0 }

  @_lifetime(borrow base)
  init(_ base: borrowing NoncopyableTrivial) { p = 0 }

  @_lifetime(borrow base)
  init<T: ~Copyable>(_ base: borrowing Box<T>) { p = 0 }

  var isEmpty: Bool { p == 0 }
}

@_addressableForDependencies
struct Base {
  var id: String

  var view: View {
    @_lifetime(borrow self)
    borrowing get { View(self) }
  }

  @_lifetime(borrow self)
  borrowing func makeView() -> View { View(self) }

  @_lifetime(borrow self)
  borrowing func makeView(_ n: Int) -> View { View(self) }

  var throwingView: View {
    @_lifetime(borrow self)
    borrowing get throws { View(self) }
  }

  @_lifetime(&self)
  mutating func makeMutableView() -> View { View(mutating: &self) }

  subscript(i: Int) -> View {
    @_lifetime(borrow self)
    borrowing get { View(self) }
  }

  subscript(detached i: Int) -> View {
    @_lifetime(immortal)
    borrowing get { View() }
  }
}

@_addressableForDependencies
struct NoncopyableBase: ~Copyable {
  var id: String

  var view: View {
    @_lifetime(borrow self)
    borrowing get { View(self) }
  }

  @_lifetime(borrow self)
  borrowing func makeView() -> View { View(self) }

  subscript(i: Int) -> View {
    @_lifetime(borrow self)
    borrowing get { View(self) }
  }
}

struct NoncopyableHolder: ~Copyable {
  var base: NoncopyableBase?
}

struct NoncopyableTrivial: ~Copyable {
  var n: Int

  var view: View {
    @_lifetime(borrow self)
    borrowing get { View(self) }
  }
}

struct TrivialHolder: ~Copyable {
  var inner: NoncopyableTrivial?
}

@_addressableForDependencies
struct Box<T: ~Copyable>: ~Copyable {
  var value: T

  var view: View {
    @_lifetime(borrow self)
    borrowing get { View(self) }
  }
}

struct Window: ~Escapable {
  var p: Int

  @_lifetime(immortal)
  init() { p = 0 }

  @_lifetime(copy view)
  init(_ view: borrowing View) { p = view.p }
}

extension View {
  var window: Window {
    @_lifetime(copy self)
    get { Window(self) }
  }

  @_lifetime(immortal)
  borrowing func detached(_ n: Int) -> Window { Window() }

  subscript(detached n: Int) -> Window {
    @_lifetime(immortal)
    borrowing get { Window() }
  }
}

struct Outer {
  var inner: Base?
}

struct Outermost {
  var outer: Outer?
}

struct Observed {
  var inner: Base? {
    didSet {}
  }
}

struct BaseHolder {
  var base: Base
}

struct NestedBaseHolder {
  var holder: BaseHolder
}

struct OptionalBaseHolder {
  var holder: BaseHolder?
}

struct NoncopyableBaseHolder: ~Copyable {
  var base: NoncopyableBase
}

struct LetInner {
  var base: Base?
}

struct LetOuter {
  let inner: LetInner
}

final class ClassLetHolder {
  let base: Base?
  let outer: Outer

  init() {
    base = Base(id: "")
    outer = Outer(inner: Base(id: ""))
  }
}

struct ClassLetWrapper {
  var holder: ClassLetHolder
}

@_addressableForDependencies
struct ConsumingBase {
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

struct ConsumingHolder {
  var field: ConsumingBase
}

struct ConsumingNoncopyableHolder: ~Copyable {
  var field: ConsumingBase
}

@_addressableForDependencies
@unsafe
struct AddressorHolder {
  var storage: UnsafeMutablePointer<ConsumingBase>

  var element: ConsumingBase {
    unsafeAddress { unsafe UnsafePointer(storage) }
  }

  subscript(i: Int) -> ConsumingBase {
    unsafeAddress { unsafe UnsafePointer(storage) + i }
  }
}

func f(_ s: View?) {}

func g(_ s: Window?) {}

func make() -> Base? { Base(id: "") }

func mayThrow() throws {}

func throwingGetter(_ b: Base?) throws {
  f(try b?.throwingView)
}

func throwingGetterInout(_ b: inout Base?) throws {
  f(try b?.throwingView)
}

func throwingGetterLocal() throws {
  let b = make()
  f(try b?.throwingView)
}

func throwingAfterChain(_ b: inout Base?) throws {
  f(b?.view)
  try mayThrow()
}

func closureCapture(_ b: Base?) {
  let c = { f(b?.view) }
  c()
}

func closureCaptureInout(_ b: inout Base?) {
  ({ f(b?.view) })()
}

func closureCaptureLocal() {
  let b = make()
  let c = { f(b?.view) }
  c()
}

func closureCaptureVar() {
  var b = make()
  let c = { f(b?.view) }
  c()
  b = nil
}

func closureCaptureNoncopyable() {
  let b: NoncopyableBase? = NoncopyableBase(id: "")
  let c = { f(b?.view) }
  c()
}

func closureCaptureNoncopyableDefer() {
  let b: NoncopyableBase? = NoncopyableBase(id: "")
  defer { f(b?.view) }
  f(nil)
}

struct ImplicitSelf {
  var opt: Base?
  let letOpt: Base?

  func implicitSelf() { f(opt?.view) }
  func implicitLet() { f(letOpt?.view) }
  mutating func implicitMutating() { f(opt?.view) }
  consuming func implicitConsuming() { f(opt?.view) }
}

func param(_ b: Base?) {
  f(b?.view)
}

func paramBoundToLet(_ b: Base?) {
  let u = b?.view
  f(u)
}

func paramIfLetBound(_ b: Base?) {
  if let u = b?.view {
    f(u)
  }
}

func localLet() {
  let b = make()
  f(b?.view)
}

func localVar() {
  var b = make()
  f(b?.view)
  b = nil
  _ = b
}

func localVarBoundToLet() {
  var b = make()
  b = make()
  let u = b?.view
  f(u)
}

func inoutBase(_ b: inout Base?) {
  f(b?.view)
}

func twoLevel(_ o: Outer?) {
  f(o?.inner?.view)
}

func twoLevelInout(_ o: inout Outer?) {
  f(o?.inner?.view)
}

func threeLevel(_ t: Outermost?) {
  f(t?.outer?.inner?.view)
}

func threeLevelInout(_ t: inout Outermost?) {
  f(t?.outer?.inner?.view)
}

func storedPropertyInout(_ o: inout Outer) {
  f(o.inner?.view)
}

func storedPropertyParam(_ o: Outer) {
  f(o.inner?.view)
}

func consumedInChain(_ b: Base?) -> Bool? {
  b?.view.isEmpty
}

func consumedInChainInout(_ b: inout Base?) -> Bool? {
  b?.view.isEmpty
}

func mutateBase(_ b: inout Base?) -> Int { 0 }

func mutateAddressorHolder(_ h: inout AddressorHolder?) -> Int { 0 }

#if !LIFETIME_RESOLUTION
// The wrapped value is copied when the chain's result is Escapable.
// -enable-lifetime-resolution reports a conflict.
func escapableResultArgumentMutation(_ b: inout Base?) -> Bool? {
  b?.makeView(mutateBase(&b)).isEmpty
}

// The wrapped value of a forced chain is copied.
func forcedChainArgumentMutation(_ b: inout Base?) {
  f((b?.makeView(mutateBase(&b)))!)
}

func detachedMethodArgumentMutation(_ b: inout Base?) {
  g(b?.view.detached(mutateBase(&b)))
}

func detachedMethodArgumentMutationLocal() {
  var b: Base? = make()
  g(b?.view.detached(mutateBase(&b)))
  b = nil
}

func detachedViewSubscriptArgumentMutation(_ b: inout Base?) {
  g(b?.view[detached: mutateBase(&b)])
}
#endif

// A result that does not depend on the base does not hold a read access to it.
func detachedSubscriptArgumentMutation(_ b: inout Base?) {
  f(b?[detached: mutateBase(&b)])
}

func detachedSubscriptArgumentMutationConsuming(_ b: consuming Base?) {
  f(b?[detached: mutateBase(&b)])
}

func detachedMethodBorrowing(_ b: borrowing Base?) {
  g(b?.view.detached(0))
}

func detachedMethodConsuming(_ b: consuming Base?) {
  g(b?.makeView().detached(0))
}

func copyStep(_ b: Base?) {
  g(b?.view.window)
}

func copyStepInout(_ b: inout Base?) {
  g(b?.view.window)
}

func copyStepBindToLet(_ b: Base?) {
  let u = b?.view.window
  g(u)
}

func noncopyableBorrowing(_ b: borrowing NoncopyableBase?) {
  f(b?.view)
}

func noncopyableInout(_ b: inout NoncopyableBase?) {
  f(b?.view)
}

func noncopyableConsuming(_ b: consuming NoncopyableBase?) {
  f(b?.view)
}

func noncopyableLocal() {
  let b: NoncopyableBase? = NoncopyableBase(id: "")
  f(b?.view)
}

func noncopyableHop(_ h: borrowing NoncopyableHolder) {
  f(h.base?.view)
}

func noncopyableGeneric<T: ~Copyable>(_ b: borrowing Box<T>?) {
  f(b?.view)
}

func noncopyableTrivialConsuming(_ b: consuming NoncopyableTrivial?) {
  f(b?.view)
}

func noncopyableTrivialInout(_ b: inout NoncopyableTrivial?) {
  f(b?.view)
}

func noncopyableTrivialHopInout(_ h: inout TrivialHolder) {
  f(h.inner?.view)
}

func observedProperty(_ o: Observed) {
  f(o.inner?.view)
}

func observedPropertyInout(_ o: inout Observed) {
  f(o.inner?.view)
}

func afterBinding(_ h: BaseHolder?) {
  f(h?.base.view)
}

func afterBindingInout(_ h: inout BaseHolder?) {
  f(h?.base.view)
}

func afterBindingLocal() {
  let h: BaseHolder? = BaseHolder(base: make()!)
  f(h?.base.view)
}

func afterBindingBoundToLet(_ h: BaseHolder?) {
  let v = h?.base.view
  f(v)
}

func twoHopsAfterBinding(_ h: NestedBaseHolder?) {
  f(h?.holder.base.view)
}

func hopBeforeAndAfterBinding(_ l: OptionalBaseHolder) {
  f(l.holder?.base.view)
}

func hopsAroundTwoBindings(_ l: OptionalBaseHolder?) {
  f(l?.holder?.base.view)
}

func hopsAroundTwoBindingsInout(_ l: inout OptionalBaseHolder?) {
  f(l?.holder?.base.view)
}

func noncopyableAfterBindingInout(_ h: inout NoncopyableBaseHolder?) {
  f(h?.base.view)
}

func noncopyableAfterBindingConsuming(_ h: consuming NoncopyableBaseHolder?) {
  f(h?.base.view)
}

func parenthesizedInout(_ b: inout Base?) {
  f((b)?.view)
}

func doublyParenthesized(_ b: Base?) {
  f(((b))?.view)
}

func parenthesizedHopInout(_ o: inout Outer) {
  f((o.inner)?.view)
}

func parenthesized(_ b: Base?) {
  f((b)?.view)
}

func parenthesizedLocal() {
  let b = make()
  f((b)?.view)
}

func parenthesizedHop(_ o: Outer) {
  f((o.inner)?.view)
}

func borrowingParam(_ b: borrowing Base?) {
  f(b?.view)
}

func consumingParam(_ b: consuming Base?) {
  f(b?.view)
}

func borrowingTwoLevel(_ o: borrowing Outer?) {
  f(o?.inner?.view)
}

func consumingTwoLevel(_ o: consuming Outer?) {
  f(o?.inner?.view)
}

func borrowingStoredProperty(_ o: borrowing Outer) {
  f(o.inner?.view)
}

func consumingStoredProperty(_ o: consuming Outer) {
  f(o.inner?.view)
}

func borrowingAfterBinding(_ h: borrowing BaseHolder?) {
  f(h?.base.view)
}

func consumingAfterBinding(_ h: consuming BaseHolder?) {
  f(h?.base.view)
}

func methodParam(_ b: Base?) {
  f(b?.makeView())
}

func methodInout(_ b: inout Base?) {
  f(b?.makeView())
}

func methodBorrowing(_ b: borrowing Base?) {
  f(b?.makeView())
}

func methodConsuming(_ b: consuming Base?) {
  f(b?.makeView())
}

func methodLocal() {
  let b = make()
  f(b?.makeView())
}

func methodMutatingInout(_ b: inout Base?) {
  f(b?.makeMutableView())
}

func methodMutatingLocal() {
  var b = make()
  f(b?.makeMutableView())
  b = nil
}

func methodNoncopyable(_ b: borrowing NoncopyableBase?) {
  f(b?.makeView())
}

func methodNoncopyableInout(_ b: inout NoncopyableBase?) {
  f(b?.makeView())
}

func methodAfterBinding(_ h: BaseHolder?) {
  f(h?.base.makeView())
}

func methodTwoLevel(_ o: Outer?) {
  f(o?.inner?.makeView())
}

func methodCopyStep(_ b: Base?) {
  g(b?.makeView().window)
}

func subscriptParam(_ b: Base?) {
  f(b?[0])
}

func subscriptInout(_ b: inout Base?) {
  f(b?[0])
}

func subscriptNoncopyable(_ b: borrowing NoncopyableBase?) {
  f(b?[0])
}

func subscriptAfterBinding(_ h: BaseHolder?) {
  f(h?.base[0])
}

func consumedBorrowingNoncopyable(_ b: borrowing NoncopyableBase?) -> Bool? {
  b?.view.isEmpty
}

func consumedBorrowingGeneric<T: ~Copyable>(_ b: borrowing Box<T>?) -> Bool? {
  b?.view.isEmpty
}

func consumedNoncopyableLocal(_ p: consuming NoncopyableHolder?) -> Bool? {
  let h = consume p
  return h?.base?.view.isEmpty
}

func letHopParam(_ o: LetOuter?) {
  f(o?.inner.base?.view)
}

func letHopInout(_ o: inout LetOuter?) {
  f(o?.inner.base?.view)
}

func letHopConsuming(_ o: consuming LetOuter?) {
  var local = o
  f(local?.inner.base?.view)
  local = nil
}

func letHopMethod(_ o: LetOuter?) {
  f(o?.inner.base?.makeView())
}

func letHopSubscript(_ o: LetOuter?) {
  f(o?.inner.base?[0])
}

func classLetProperty(_ h: ClassLetHolder) {
  f(h.base?.view)
}

func classLetPropertyInout(_ h: inout ClassLetHolder) {
  f(h.base?.view)
}

func classLetPropertyLocal() {
  let h = ClassLetHolder()
  f(h.base?.view)
}

func classLetPropertyBoundToLet(_ h: ClassLetHolder) {
  let v = h.base?.view
  f(v)
}

func classLetMember(_ h: ClassLetHolder) {
  f(h.outer.inner?.view)
}

func classLetInStruct(_ w: ClassLetWrapper) {
  f(w.holder.base?.view)
}

func classLetMethod(_ h: ClassLetHolder) {
  f(h.base?.makeView())
}

let globalLet: Base? = Base(id: "")
let globalLetHolder = BaseHolder(base: Base(id: ""))
let globalLetOuter = Outer(inner: Base(id: ""))

func globalLetChain() {
  f(globalLet?.view)
}

func globalLetMethod() {
  f(globalLet?.makeView())
}

func globalLetBoundToLet() {
  let v = globalLet?.view
  f(v)
}

func globalLetUsedInChain() {
  _ = globalLet?.view.isEmpty
}

func globalLetMember() {
  f(globalLetOuter.inner?.view)
}

func globalLetField() {
  f(globalLetHolder.base.view)
}

func consumeAfterChain(_ b: inout Base?) {
  f(b?.view)
  _ = consume b
  b = nil
}

func consumeAfterChainParam(_ b: consuming Base?) {
  f(b?.view)
  _ = consume b
}

func consumeAfterFieldView() {
  var h = BaseHolder(base: Base(id: ""))
  f(h.base.view)
  _ = consume h
  h = BaseHolder(base: Base(id: ""))
}

func consumeAfterChainLocal() {
  var b: Base? = Base(id: "")
  _ = b?.view.isEmpty
  _ = consume b
  b = nil
}

func consumingGetterConsuming(_ b: consuming ConsumingBase?) {
  f(b?.consumedView)
}

func consumingGetterInout(_ b: inout ConsumingBase?) {
  f(b?.consumedView)
}

func consumingGetterPlain(_ b: ConsumingBase?) {
  f(b?.consumedView)
}

func consumingGetterLocal() {
  let b: ConsumingBase? = ConsumingBase(id: "")
  f(b?.consumedView)
}

func consumingSubscriptConsuming(_ b: consuming ConsumingBase?) {
  f(b?[0])
}

func consumingFieldConsuming(_ h: consuming ConsumingHolder?) {
  f(h?.field.consumedView)
}

func consumingFieldBorrowingNoncopyable(_ h: borrowing ConsumingNoncopyableHolder?) {
  f(h?.field.consumedView)
}

// A consuming accessor copies the value an addressor returns for a borrowed base.
func consumingThroughAddressor(_ h: borrowing AddressorHolder?) {
  f(unsafe h?.element.consumedView)
}

// A consuming accessor does not hold a read access to a base that can change.
func consumingThroughAddressorArgumentMutation(_ h: inout AddressorHolder?) {
  f(unsafe h?[mutateAddressorHolder(&h)].consumedView)
}
