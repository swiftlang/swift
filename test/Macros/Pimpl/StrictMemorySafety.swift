// REQUIRES: swift_swift_parser

// RUN: %target-swift-frontend %s -emit-sil -o /dev/null -plugin-path %swift-plugin-dir -strict-memory-safety -verify

// The expansion has no strict-memory-safety warnings. The properties and the
// instance lifecycle methods are safe to use; the static functions, which
// take or return the raw pointer, are `@unsafe`.

final class Ref {}

// The owner holds a raw pointer, which the user has to vouch for.
@safe final class Owner {
  var pImpl: UnsafeMutableRawPointer?
}

@Pimpl("pImpl")
extension Owner {
  var count: Int = 0
  var name: String = ""
  weak var delegate: Ref?
}

@safe struct Value {
  var storage: UnsafeMutableRawPointer?
}

@Pimpl("storage", valueType: true)
extension Value {
  var names: [String] = []
}

func useProperties(_ owner: Owner) -> Int {
  owner.count += 1
  owner.name.append("x")
  owner.delegate = nil
  return owner.count + owner.name.count
}

// From outside.
func useLifecycle(_ owner: Owner, _ value: inout Value) {
  owner.initPimpl(count: 1)
  owner.deinitPimpl()
  value.initPimpl()
  value.names.append("x")
  value.deinitPimpl()
}

// With implicit `self`, in another extension.
extension Owner {
  func reset() {
    deinitPimpl()
    initPimpl()
  }
}

func useStatics() {
  // expected-warning@+2 {{expression uses unsafe constructs but is not marked with 'unsafe'}}
  // expected-note@+1 {{reference to unsafe static method 'allocatePimpl(count:name:delegate:)'}}
  let pointer = Owner.allocatePimpl()
  unsafe Owner.destroyPimpl(pointer)
}

// Fields of unsafe types. Using them is unsafe, as it is for stored
// properties, and so is creating the storage with values for them. Freeing it
// isn't.
@safe final class UnsafeFields {
  var pImpl: UnsafeMutableRawPointer?
}

@Pimpl
extension UnsafeFields {
  var pointer: UnsafeMutablePointer<Int>?
  var opaque: OpaquePointer?
  var unmanaged: Unmanaged<Ref>?
}

func useUnsafeFields(_ owner: UnsafeFields) {
  // expected-warning@+2 {{expression uses unsafe constructs but is not marked with 'unsafe'}}
  // expected-note@+1 {{reference to instance method 'initPimpl(pointer:opaque:unmanaged:)' involves unsafe type 'UnsafeMutablePointer<Int>'}}
  owner.initPimpl()
  _ = unsafe owner.pointer
  owner.deinitPimpl()
}

// An unsafe owner makes every use unsafe, as every other use of the type is.
@unsafe final class UnsafeOwner {
  var pImpl: UnsafeMutableRawPointer?
}

@Pimpl
extension UnsafeOwner {
  var count: Int = 0
}

func useUnsafeOwner(_ owner: UnsafeOwner) {
  // expected-warning@+3 {{expression uses unsafe constructs but is not marked with 'unsafe'}}
  // expected-note@+2 {{argument 'self' in call to instance method 'initPimpl' has unsafe type 'UnsafeOwner'}}
  // expected-note@+1 {{reference to parameter 'owner' involves unsafe type 'UnsafeOwner'}}
  owner.initPimpl()
  // expected-warning@+2 {{expression uses unsafe constructs but is not marked with 'unsafe'}}
  // expected-note@+1 {{reference to parameter 'owner' involves unsafe type 'UnsafeOwner'}}
  owner.count += 1
  unsafe owner.deinitPimpl()
}

// `@safe` on the extension makes those uses safe, but not the static
// functions, whose `@unsafe` wins.
@unsafe final class VouchedOwner {
  var pImpl: UnsafeMutableRawPointer?
}

@safe @Pimpl
extension VouchedOwner {
  var count: Int = 0
}

func useVouchedOwner(_ owner: VouchedOwner) {
  owner.initPimpl()
  owner.count += 1
  owner.deinitPimpl()
  // expected-warning@+2 {{expression uses unsafe constructs but is not marked with 'unsafe'}}
  // expected-note@+1 {{reference to unsafe static method 'destroyPimpl'}}
  VouchedOwner.destroyPimpl(nil)
}
