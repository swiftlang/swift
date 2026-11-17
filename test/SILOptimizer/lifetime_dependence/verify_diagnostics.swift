// RUN: %target-swift-frontend -primary-file %s -parse-as-library -emit-sil \
// RUN:   -o /dev/null \
// RUN:   -verify \
// RUN:   -sil-verify-all \
// RUN:   -enable-builtin-module \
// RUN:   -module-name test \
// RUN:   -define-availability "Span 0.1:macOS 9999, iOS 9999, watchOS 9999, tvOS 9999, visionOS 9999" \
// RUN:   -enable-experimental-feature Lifetimes \
// RUN:   -enable-experimental-feature AddressableParameters

// REQUIRES: swift_feature_Lifetimes
// REQUIRES: swift_feature_AddressableParameters

// Test diagnostic output for interesting corner cases. Similar to semantics.swift, but this tests corner cases in the
// implementation as opposed to basic language rules.

import Builtin

struct Borrow<T: ~Copyable>: Copyable, ~Escapable {
  let pointer: UnsafePointer<T>

  @_lifetime(borrow value)
  init(_ value: borrowing @_addressable T) {
    pointer = UnsafePointer(Builtin.unprotectedAddressOfBorrow(value))
  }

  subscript() -> T {
    unsafeAddress {
      pointer
    }
  }
}

struct A {}

func useA(_:A){}

public struct NE : ~Escapable {}

public struct NCE : ~Copyable & ~Escapable {}

public struct NEImmortal: ~Escapable {
  @_lifetime(immortal)
  public init() {}
}

struct CNE<T: ~Escapable>: ~Escapable {
    let ne: T
    @_lifetime(copy ne)
    init(ne: T) {
        self.ne = ne
    }
}

class C {}

struct Holder {
  var c: C? = nil
}

// Generic non-Escapable for indirect values.
struct GNE<T> : ~Escapable {
  let t: T
  @_lifetime(borrow t)
  init(t: borrowing T) { self.t = copy t }
}  

@_silgen_name("forward")
@_lifetime(copy arg)
func forward<T>(_ arg: GNE<T>) -> GNE<T>

@_silgen_name("getGeneric")
@_lifetime(borrow holder)
func getGeneric<T: ~Escapable>(_ holder: borrowing Holder, _: T.Type) -> T

func mutate(_: inout Holder) {}

// Test that conditionally returning an Optional succeeds.
//
// See scope_fixup.sil: testReturnPhi.
@available(Span 0.1, *)
extension Array {
  @_lifetime(&self)
  mutating func getOptionalMutableSpan() -> MutableSpan<Element>? {
    if count == 0 {
      return nil
    }
    return mutableSpan
  }
}

// Test that returning an immutable Span from an inout Array.
//
// See scope_fixup.sil: testNestedModRead.
@available(Span 0.1, *)
@inline(never)
@_lifetime(&array)
func getImmutableSpan(_ array: inout [Int]) -> Span<Int> {
 return array.span
}

struct NCInt: ~Copyable {
  var i: Int

  @_lifetime(borrow self)
  func getNE() -> NEInt {
    NEInt(owner: self)
  }
}

public struct NEInt: ~Escapable {
  var i: Int

  @_lifetime(borrow owner)
  init(owner: borrowing NCInt) {
    self.i = owner.i
  }

  @_lifetime(immortal)
  init(immortal i: Int) {
    self.i = i
  }
}

struct TestDeinitCallsAddressor: ~Copyable, ~Escapable {
  let a: Borrow<A>

  deinit {
    useA(a[])
  }
}

struct NCBuffer: ~Copyable {
  fileprivate let buffer: UnsafeMutableRawBufferPointer

  public init() {
    let ptr = UnsafeMutableRawPointer.init(bitPattern: 0)
    self.buffer = UnsafeMutableRawBufferPointer(start: ptr, count: 0)
  }

  public var bytes: Span<UInt8> {
    @_lifetime(borrow self)
    borrowing get {
      let span: Span<UInt8> = Span(_unsafeBytes: self.buffer.bytes)
      return span
    }
  }
}

// Test a borrowed dependency on an address
@_lifetime(immortal)
public func testGenericDep<T: ~Escapable>(type: T.Type) -> T {
  let holder = Holder()
  let result = getGeneric(holder, type)
  // expected-error @-1{{lifetime-dependent variable 'result' escapes its scope}}
  // expected-note  @-3{{it depends on the lifetime of variable 'holder'}}
  return result
  // expected-note @-1{{this use causes the lifetime-dependent value to escape}}
}

// Test diagnostics on implicit accessors.
public struct ImplicitAccessors {
  let c: C

  public var neComputed: NEImmortal {
    get {
      NEImmortal()
    }
    set {
    }
  }
}

public struct NoncopyableImplicitAccessors : ~Copyable & ~Escapable {
  public var ne: NE

  public var neComputedCopy: NE {
    @_lifetime(copy self)
    get { ne }

    @_lifetime(self: copy newValue)
    set {
      ne = newValue
    }
  }
}

struct HasMethods {
  @_lifetime(borrow self)
  func data(index: Int) -> NEImmortal {
    NEImmortal()
  }
}

func testClosureCapture1(_ a: HasMethods) {
  let fn = a.data
  // expected-error @-1{{lifetime-dependent value escapes its scope}}
  // expected-note  @-2{{it depends on a closure capture; this is not yet supported}}
  // expected-note  @-3{{this use causes the lifetime-dependent value to escape}}
  _ = consume fn

  let fn2 = a.data(index:)
  // expected-error @-1{{lifetime-dependent value escapes its scope}}
  // expected-note  @-2{{it depends on a closure capture; this is not yet supported}}
  // expected-note  @-3{{this use causes the lifetime-dependent value to escape}}
  _ = consume fn2

  // FIXME: rdar://150073405 ([SILGen] support synthesized _modify on top of borrowed getters with library evolution)
  //
  // withUnsafePointer is disabled because it generates a reabstraction thunk, which is impossible to diagenose.
  /*
  withUnsafePointer(to: a.data) { fptr in
    // future-error @-1{{lifetime-dependent value escapes its scope}}
    // future-note  @-2{{it depends on a closure capture; this is not yet supported}}
    // future-note  @-3{{this use causes the lifetime-dependent value to escape}}
    }
   */
}

public struct InlineInt: BitwiseCopyable {
  var val: UInt64

  var span: RawSpan {
    @_addressableSelf
    @_lifetime(borrow self) borrowing get {
      let buf = UnsafeRawBufferPointer(start: UnsafeRawPointer(Builtin.addressOfBorrow(val)), count: 1)
      let span = RawSpan(_unsafeBytes: buf)
      return unsafe _overrideLifetime(span, borrowing: val)
    }
  }
}

// =============================================================================
// Indirect ~Escapable results
// =============================================================================

@_lifetime(copy arg1)
func testIndirectForwardedResult<T>(arg1: GNE<T>) -> GNE<T> {
  forward(arg1)
}

@_lifetime(copy arg1)
func testIndirectNonForwardedResult<T>(arg1: GNE<T>, arg2: GNE<T>) -> GNE<T> {
  // expected-error @-1{{lifetime-dependent variable 'arg2' escapes its scope}}
  // expected-note  @-2{{it depends on the lifetime of argument 'arg2'}}
  forward(arg2) // expected-note {{this use causes the lifetime-dependent value to escape}}
}

// =============================================================================
// Coroutines
// =============================================================================

// Test _read of a noncopyable type with a dead-end (end_borrow)
//
// rdar://153479358 (Compiler crash when force-unwrapping optional ~Copyable type)
class ClassStorage {
  private var nc: NCInt?

  init(nc: consuming NCInt?) {
    self.nc = nc
  }

  func readNoncopyable() {
    let ne = self.nc!.getNE()
    _ = ne
  }
}

struct AddressOnlyNE<T>: ~Copyable, ~Escapable {
  let ne: NEInt
  let t: T

  @_lifetime(copy ne)
  init(ne: NEInt, t: T) {
    self.ne = ne
    self.t = t
  }

  @_lifetime(copy self)
  borrowing func getNE() -> NEInt { ne }
}

struct AddressOnlyNEReader<T>: ~Copyable {
  let t: T

  subscript(copy ne: NEInt) -> AddressOnlyNE<T> {
    @_lifetime(copy ne)
    _read { yield AddressOnlyNE(ne: ne, t: t) }
  }
}

// FIXME: rdar://195575837 The result depends on 'ne', so this should be
// diagnosed as an escape. The 'copy' dependence of an address-only yield on an
// argument is lost.
@_lifetime(immortal)
func testAddressOnlyYieldEscape<T>(_ reader: borrowing AddressOnlyNEReader<T>,
                                   _ ne: NEInt) -> NEInt {
  reader[copy: ne].getNE()
}

// =============================================================================
// Immortal
// =============================================================================

@_lifetime(immortal)
func testVoid() -> NEInt {
  let ne = NEInt(immortal: 3)
  return _overrideLifetime(ne, borrowing: ())
}

// =============================================================================
// Optional
// =============================================================================

// A view that contains some arbitrary opaque type, making it address-only, but also depends on an unsafe pointer.
public struct AddressOnlyMutableView<T> : ~Copyable, ~Escapable {
  let t: T

  // placeholder
  @_lifetime(borrow holder)
  init(holder: borrowing Holder, t: T) { self.t = t }

  mutating func modify() {}
}

// Return an address-only optional view (requiring switch_enum_addr).
@_silgen_name("addressOnlyMutableView")
@_lifetime(&holder)
func addressOnlyMutableView<T>(holder: inout Holder, with t: T) -> AddressOnlyMutableView<T>?

// rdar://151231236 ([~Escapable] Missing 'overlapping acceses' error when called from client code, but exact same code
// produces error in same module)
//
// Extend the access scope for &holder across the switch_enum_addr required to unwrap Optional<AddressOnlyMutableView>.
func testSwitchAddr<T>(holder: inout Holder, t: T) {
  // mutableView must be a 'var' to require local variable data flow.
  var mutableView = addressOnlyMutableView(holder: &holder, with: t)! // expected-error {{overlapping accesses to 'holder', but modification requires exclusive access; consider copying to a local variable}}
  mutate(&holder) // expected-note {{conflicting access is here}}
  mutableView.modify()
}

// =============================================================================
// Throwing
// =============================================================================

@available(Span 0.1, *)
func mutableSpanMayThrow(_: borrowing MutableSpan<Int>) throws {}

@available(Span 0.1, *)
func testSpanMayThrow(buffer: inout [Int]) {
  let bufferSpan = buffer.mutableSpan
  try! mutableSpanMayThrow(bufferSpan)
}

// =============================================================================
// inout
// =============================================================================

@available(Span 0.1, *)
func inoutToImmortal(_ s: inout RawSpan) {
  let tmp = RawSpan(_unsafeBytes: UnsafeRawBufferPointer(start: nil, count: 0))
  s = _overrideLifetime(tmp, borrowing: ())
}

// rdar://192215241 ([lifedep] Miscompilation due to undiagnosed escaping span assigned to an immortal property)
//
// 'self: copy self' does not allow 'self' to depend on a borrow of its own storage.
@available(Span 0.1, *)
struct InoutSelfSpanHolder: ~Escapable {
  var view: Span<UInt8>
  var owned: [UInt8]

  @_lifetime(immortal)
  init(owned: [UInt8]) { view = Span(); self.owned = owned }

  @_lifetime(self: copy self)
  mutating func repoint() { // expected-error{{lifetime-dependent variable 'self' escapes its scope}}
    view = owned.span // expected-note{{it depends on this scoped access to variable 'self'}}
  } // expected-note{{this use causes the lifetime-dependent value to escape}}
}

// =============================================================================
// addressable dependencies
// =============================================================================

@available(Span 0.1, *)
var values: InlineArray<_, Int> = [0, 1, 2]

@available(Span 0.1, *)
func getValues() -> InlineArray<3, Int> { values }

// Test a trivial global variable used by addressableForDependencies (InlineArray.span). This either requires a direct address
// to the global or it requires extension of the local stack allocation by LifetimeDependenceScopeFixup.
//
// rdar://159680262 ([nonescapable] diagnose dependence on a temporary copy of a global array)
@available(Span 0.1, *)
func readGlobalSpan() -> Int {
  let span = values.span
  return span[3]
}

// Test a trivial global variable used by addressableForDependencies (InlineArray.span).
//
// TODO: This will no longer be an error when SILGen passes a direct address to the global instead of a temporary stack
// allocation: rdar://151320168 ([nonescapable] support immortal span over global array)
@available(Span 0.1, *)
@_lifetime(immortal)
func returnGlobalSpan() -> Span<Int> {
  let span = values.span // expected-error{{lifetime-dependent variable 'span' escapes its scope}}
  // expected-note@-1{{it depends on this scoped access to variable 'values'}}
  return span // expected-note{{this use causes the lifetime-dependent value to escape}}
}

// Test a trivial temporary stack allocation used by addressableForDependencies
// (InlineArray.span). LifetimeDependenceScopeFixup needs to extend the local stack allocation.
@available(Span 0.1, *)
func readTempSpan() -> Int {
  let span = getValues().span
  return span[3]
}

// Test a trivial temporary stack allocation used by addressableForDependencies (InlineArray.span). This illegally
// returns an address into a temporary.
@available(Span 0.1, *)
@_lifetime(immortal)
func returnTempSpan() -> Span<Int> {
  let span = getValues().span // expected-error{{lifetime-dependent variable 'span' escapes its scope}}
  // expected-note@-1{{it depends on the lifetime of this parent value}}
  return span // expected-note{{this use causes the lifetime-dependent value to escape}}
}

// Test a trivial temporary stack allocation used by an addressable parameter
// (Borrow.init). LifetimeDependenceScopeFixup needs to extend the local stack allocation.
@available(Span 0.1, *)
func readTempBorrow() -> Int {
  let borrow = Borrow(3)
  return borrow[]
}

// Test a trivial temporary stack allocation used by an addressable parameter (Borrow.init). This illegally returns an
// address into a temporary.
@available(Span 0.1, *)
@_lifetime(immortal)
func returnTempBorrow() -> Borrow<Int> {
  let span = Borrow(3) // expected-error{{lifetime-dependent variable 'span' escapes its scope}}
  // expected-note@-1{{it depends on the lifetime of this parent value}}
  return span // expected-note{{this use causes the lifetime-dependent value to escape}}
}

// Test dependence on the temporary stack address of a trivial value. computeAddressableRange must extend the lifetime
// of 'inline' into the unreachable.
//
// This test requires InlineInt to be a trivial value defined in this module so that inline.span generates:
//
//     %temp = alloc_stack
//     store %arg to [trivial] temp
//     apply %get_span(%temp)
//
// If we use InlineArray instead, we get a store_borrow, which is a completely different situation.
func test(inline: InlineInt) {
  inline.span.withUnsafeBytes { _ = $0 }
}

// =============================================================================
// Closures
//
// TODO: Add more diagnostic tests when implementing closure context
// dependencies, including SILOptimizer diagnostic tests such as the one this
// originated as.
// =============================================================================

func takesEscapingClosure(_: @escaping ()->()) {}

/// Test an autoclosure that invokes a mutable method where `Self: ~Escapable`.
/// The @inout_aliasable argument has an implicit @_lifetime(capture: copy capture),
/// and no begin_access [dynamic] is present in the closure.
extension MutableSpan {
  @_lifetime(self: copy self)
  public mutating func canUpdate() -> Bool { return true }

  @_lifetime(self: copy self)
  public mutating func testAutoclosure(z: Bool) -> Bool {
    if z && canUpdate() {
      return true
    }
    return false
  }
}

/// '_overrideLifetime(arg, copying: ())' quiets the diagnostics on the caller side. But, when diagnosing the closure
/// body itself, lifetime analysis must handle the boxed value.
///
/// rdar://170592353 (lifetime-dependent variable 'overriddenLifetime' escapes its scope)
func testMutableCapture(arg: consuming NCE, action: @escaping (inout NCE) -> ()) {
  var item = _overrideLifetime(arg, copying: ())
  takesEscapingClosure {
    action(&item)
  }
}

// Explicit dependence on a nonescaping closure context.
@_lifetime(body)
func testBasicExplicitClosureDependency(body: () -> NE) -> NE {
  return body()
}

// Implicit dependence on a nonescaping closure context.
func testBasicClosureDependency(body: () -> NE) -> NE {
  return body()
}

// Implicit dependence on a nonescaping closure context. The result is escaping in the current generic context, so
// should not be diagnosed as an escape.
func testIndirectClosureResult<T>(f: () -> CNE<T>) -> CNE<T> {
  return f()
}

// =============================================================================
// Local variable analysis - address uses
// =============================================================================

func dynamicCastGood<T>(_ span: Span<T>) {
  if let intSpan = span as? Span<Int> {
    _ = intSpan
  }
}

@_lifetime(immortal)
func dynamicCastBad<T>(_ span: Span<T>) -> Span<Int> {
  if let intSpan = span as? Span<Int> { // expected-error{{lifetime-dependent variable 'intSpan' escapes its scope}}
    // expected-note @-2{{it depends on the lifetime of argument 'span'}}
    return intSpan // expected-note{{this use causes the lifetime-dependent value to escape}}
  }
  return Span<Int>()
}


struct Wrapper<T: BitwiseCopyable>: ~Escapable {
  private let span: Span<T>

  @_lifetime(copy span)
  init(span: borrowing Span<T>) {
    self.span = copy span
  }
}

struct SuperWrapper<T: BitwiseCopyable>: ~Escapable {
  private let wrapper: Wrapper<T>

  // An extra field forces a projection on 'self' within the initializer without any access scope.
  var depth: Int = 0

  // Make sure that LocalVariableUtils can successfully analyze 'self'. That's required to determine that the assignment
  // of `wrapper` is returned without escaping
  @_lifetime(copy span)
  init(span: borrowing Span<T>) {
    self.wrapper = Wrapper(span: span)
  }
}

// =============================================================================
// Static accessors
// =============================================================================

@available(Span 0.1, *)
struct TestStaticProperty {
  static let staticArray = [0, 1]

  static let staticSpan = staticArray.span
}

@available(Span 0.1, *)
class TestStaticClassProperty {
  static let staticArray = [0, 1]

  static let staticSpan = staticArray.span
}

// =============================================================================
// Builtin.Borrow
// =============================================================================

// rdar://176564359 ([nonescapable] support Builtin.makeBorrow in lifetime diagnostics)
struct TestBuiltinBorrowInit<T: ~Copyable & ~Escapable>: ~Escapable {
  private let ref: Builtin.Borrow<T>

  @_lifetime(borrow target)
  init(_ target: borrowing T) {
    self.ref = Builtin.makeBorrow(target)
  }
}

// =============================================================================
// Reassignment
// =============================================================================

// Test reassignment of a lifetime-dependent variable to a value that depends on a narrower scope.
@available(Span 0.1, *)
struct UniqueArray: ~Copyable {
  var ptr: UnsafeMutablePointer<Int>

  init() {
    ptr = .allocate(capacity: 1)
  }

  var mutableSpan: MutableSpan<Int> {
    @_lifetime(&self)
    mutating get {
      MutableSpan(_unsafeStart: ptr, count: 1)
    }
  }

  deinit {
    ptr.deallocate()
  }
}

@available(Span 0.1, *)
func useSpan(_: borrowing MutableSpan<Int>) {}

@available(Span 0.1, *)
func testReassignFromNarrowerScope() {
  var ms = MutableSpan<Int>() // expected-error{{lifetime-dependent variable 'ms' escapes its scope}}
  useSpan(ms)

  do {
    var ua = UniqueArray()
    ms = ua.mutableSpan // expected-note{{it depends on this scoped access to variable 'ua'}}
  }
  useSpan(ms) // expected-note{{this use of the lifetime-dependent value is out of scope}}
}
