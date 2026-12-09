// REQUIRES: swift_swift_parser
// REQUIRES: swift_feature_PimplMacro
// REQUIRES: synchronization

// DEFINE: %{pimpl} = -plugin-path %swift-plugin-dir -enable-experimental-feature PimplMacro
// RUN: %target-typecheck-verify-swift %{pimpl} -target %target-swift-6.0-abi-triple \
// RUN:   -verify-additional-prefix inactive-
// RUN: %target-typecheck-verify-swift %{pimpl} -target %target-swift-6.0-abi-triple \
// RUN:   -verify-additional-prefix active- -D ACTIVE

// Properties that `@Pimpl` can't move are diagnosed and stay stored
// properties, which an extension can't have.

import Synchronization

final class Owner {
  var pImpl: UnsafeMutableRawPointer?
}

@propertyWrapper struct Clamped { var wrappedValue: Int }
@globalActor actor Renderer { static let shared = Renderer() }
struct Wrapped: ~Copyable { let flag = Atomic<Bool>(false) }

@Pimpl
extension Owner {
  // expected-error@+3 {{'@Pimpl' cannot back 'name' with out-of-line storage because it is declared with 'let'; use 'var' instead}}
  // expected-note@+2 {{replace 'let' with 'var'}} {{3-6=var}}
  // expected-error@+1 {{extensions must not contain stored properties}}
  let name: String

  // expected-error@+2 {{'@Pimpl' requires an explicit type annotation on 'inferred'}}
  // expected-error@+1 {{extensions must not contain stored properties}}
  var inferred = 0

  // expected-error@+3 {{'@Pimpl' requires each property to be declared separately}}
  // expected-error@+2 {{extensions must not contain stored properties}}
  // expected-error@+1 {{extensions must not contain stored properties}}
  var x: Double = 0, y: Double = 0

  // expected-error@+3 {{'@Pimpl' requires each property to be declared with a simple name}}
  // expected-error@+2 {{extensions must not contain stored properties}}
  // expected-error@+1 {{extensions must not contain stored properties}}
  var (a, b): (Int, Int) = (0, 0)

  // expected-error@+2 {{'@Pimpl' cannot back 'cache' with out-of-line storage because it is 'lazy'}}
  // expected-error@+1 {{extensions must not contain stored properties}}
  lazy var cache: [Int] = []

  // expected-error@+2 {{'@Pimpl' cannot back 'observed' with out-of-line storage because it has property observers}}
  // expected-error@+1 {{extensions must not contain stored properties}}
  var observed: Int = 0 { didSet {} }

  // A macro can't tell a property wrapper from a global actor, so wrappers
  // are left to the compiler.
  // expected-error@+1 {{non-static property 'clamped' declared inside an extension cannot have a wrapper}}
  @Clamped var clamped: Int = 0

  // expected-error@+2 {{'@Pimpl' cannot back 'opaque' with out-of-line storage because its type 'some Collection' is opaque}}
  // expected-error@+1 {{extensions must not contain stored properties}}
  var opaque: some Collection = [1]

  // `Atomic`, `AtomicLazyReference` and `Mutex` must be declared with `let`,
  // so this is diagnosed before the `let`, without a fix-it.
  // expected-error@+2 {{'@Pimpl' cannot back 'flag' with out-of-line storage because 'Atomic<Bool>' must be declared with 'let'; wrap it in a noncopyable struct}}
  // expected-error@+1 {{extensions must not contain stored properties}}
  let flag: Atomic<Bool> = Atomic(false)
  // expected-error@+2 {{'@Pimpl' cannot back 'lock' with out-of-line storage because 'Synchronization.Mutex<Int>' must be declared with 'let'; wrap it in a noncopyable struct}}
  // expected-error@+1 {{extensions must not contain stored properties}}
  let lock: Synchronization.Mutex<Int>

  // A property inside `#if` is diagnosed in every clause, active or not,
  // since `allocatePimpl` can't have conditional parameters.
#if ACTIVE
  // expected-error@+2 {{'@Pimpl' cannot back 'active' with out-of-line storage because it is inside '#if'}}
  // expected-active-error@+1 {{extensions must not contain stored properties}}
  var active: Int = 0
#else
  // expected-error@+2 {{'@Pimpl' cannot back 'inactive' with out-of-line storage because it is inside '#if'}}
  // expected-inactive-error@+1 {{extensions must not contain stored properties}}
  var inactive: Int = 0
  #if os(macOS) || !os(macOS)
  // expected-error@+2 {{'@Pimpl' cannot back 'nested' with out-of-line storage because it is inside '#if'}}
  // expected-inactive-error@+1 {{extensions must not contain stored properties}}
  var nested: Int = 0
  #endif
#endif

  // These are fine, including a global actor with any name.
  var wrapped: Wrapped = Wrapped()
  @MainActor var isolated: Int = 0
  @Renderer var rendered: Int = 0
  func method() {}
}

/// A type of one's own named like a Synchronization type is fine.
final class Mutex {}
final class OwnMutexOwner {
  var pImpl: UnsafeMutableRawPointer?
}

@Pimpl
extension OwnMutexOwner {
  var lock: Mutex = Mutex()
}

/// `Self` in a property's type would mean the storage class.
struct Node {
  var pImpl: UnsafeMutableRawPointer?
}

@Pimpl
extension Node {
  // expected-error@+2 {{'@Pimpl' cannot back 'children' with out-of-line storage because its type '[Self]' uses 'Self'; write the type's name instead}}
  // expected-error@+1 {{extensions must not contain stored properties}}
  var children: [Self] = []
  var siblings: [Node] = []
}

/// The pointer argument has to be a property name.
final class BadPointerOwner {
  var pImpl: UnsafeMutableRawPointer?
  var guts = Guts()
  struct Guts { var pointer: UnsafeMutableRawPointer? }
}

// expected-error@+1 {{'@Pimpl' requires the name of the 'UnsafeMutableRawPointer' property that holds the storage, not 'not a name'}}
@Pimpl("not a name")
extension BadPointerOwner {
  var name: String // expected-error {{extensions must not contain stored properties}}
}

// expected-error@+1 {{'@Pimpl' requires the name of the 'UnsafeMutableRawPointer' property that holds the storage, not 'guts.pointer'}}
@Pimpl("guts.pointer")
extension BadPointerOwner {
  var count: Int // expected-error {{extensions must not contain stored properties}}
}

final class EmptyPointerOwner {
  var pImpl: UnsafeMutableRawPointer?
}

// expected-error@+1 {{'@Pimpl' requires the name of the 'UnsafeMutableRawPointer' property that holds the storage, not ''}}
@Pimpl("")
extension EmptyPointerOwner {
  var name: String // expected-error {{extensions must not contain stored properties}}
}

/// The pointer's name has to be known at expansion time.
let pointerName = "pImpl"
final class NonLiteralPointerOwner {
  var pImpl: UnsafeMutableRawPointer?
}

// expected-error@+1 {{'@Pimpl' requires a string literal naming the 'UnsafeMutableRawPointer' property that holds the storage}}
@Pimpl(pointerName)
extension NonLiteralPointerOwner {
  var name: String // expected-error {{extensions must not contain stored properties}}
}

let copyable = true
final class NonLiteralCopyableOwner {
  var pImpl: UnsafeMutableRawPointer?
}

// expected-error@+1 {{'@Pimpl' requires a Boolean literal for 'copyable'}}
@Pimpl(copyable: copyable)
extension NonLiteralCopyableOwner {
  var name: String // expected-error {{extensions must not contain stored properties}}
}

// expected-error@+1 {{'@Pimpl' can only be applied to an extension}}
@Pimpl
final class NotAnExtension {
  var pImpl: UnsafeMutableRawPointer?
}
