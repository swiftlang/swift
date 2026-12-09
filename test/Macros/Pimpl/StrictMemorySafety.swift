// REQUIRES: swift_swift_parser
// REQUIRES: swift_feature_PimplMacro

// DEFINE: %{pimpl} = -plugin-path %swift-plugin-dir -enable-experimental-feature PimplMacro
// RUN: %target-swift-frontend %s %{pimpl} -emit-sil -strict-memory-safety -verify -o /dev/null

// The expansion has no strict-memory-safety warnings. The properties are safe
// to use; the functions that manage the storage, which take or return the raw
// pointer, are `@unsafe`.

final class Ref {}

// The owner holds a raw pointer, which the user has to vouch for.
@safe final class Owner {
  var pImpl: UnsafeMutableRawPointer?
}

@Pimpl("pImpl", copyable: true)
extension Owner {
  var count: Int = 0
  var name: String = ""
  weak var delegate: Ref?
}

@safe struct Value {
  var storage: UnsafeMutableRawPointer?
}

@Pimpl("storage", copyable: true)
extension Value {
  var names: [String] = []
}

func useProperties(_ owner: Owner) -> Int {
  owner.count += 1
  owner.name.append("x")
  owner.delegate = nil
  return owner.count + owner.name.count
}

func useValue(_ value: inout Value) -> Int {
  value.names.append("x")
  return value.names.count
}

func useStatics() {
  // expected-warning@+2 {{expression uses unsafe constructs but is not marked with 'unsafe'}}
  // expected-note@+1 {{reference to unsafe static method 'allocatePimpl(count:name:delegate:)'}}
  let pointer = Owner.allocatePimpl()
  // expected-warning@+3 {{expression uses unsafe constructs but is not marked with 'unsafe'}}
  // expected-note@+2 {{reference to unsafe static method 'copyPimpl'}}
  // expected-note@+1 {{reference to let 'pointer' involves unsafe type 'UnsafeMutableRawPointer'}}
  let copy = Owner.copyPimpl(pointer)
  unsafe Owner.destroyPimpl(copy)
  unsafe Owner.destroyPimpl(pointer)
}

// Fields of unsafe types. Using them is unsafe, as it is for stored
// properties.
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
  // expected-note@+1 {{reference to property 'pointer' involves unsafe type 'UnsafeMutablePointer<Int>'}}
  _ = owner.pointer
  _ = unsafe owner.opaque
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
  // expected-warning@+2 {{expression uses unsafe constructs but is not marked with 'unsafe'}}
  // expected-note@+1 {{reference to parameter 'owner' involves unsafe type 'UnsafeOwner'}}
  owner.count += 1
  _ = unsafe owner.count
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
  owner.count += 1
  // expected-warning@+2 {{expression uses unsafe constructs but is not marked with 'unsafe'}}
  // expected-note@+1 {{reference to unsafe static method 'destroyPimpl'}}
  VouchedOwner.destroyPimpl(nil)
}
