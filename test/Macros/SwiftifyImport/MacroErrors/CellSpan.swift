// REQUIRES: swift_swift_parser
// REQUIRES: swift_feature_Lifetimes

// RUN: %target-typecheck-verify-swift %s -swift-version 5 -module-name main -disable-availability-checking -plugin-path %swift-plugin-dir -enable-experimental-feature Lifetimes

// expected-error@+1{{cellSpan requires a nonescaping parameter}}
@_SwiftifyImport(.countedBy(pointer: .param(1), count: "len"), .cellSpan(pointer: .param(1)))
func escaping(_ p: UnsafeMutablePointer<CInt>, _ len: CInt) {
}

// expected-error@+1{{cellSpan requires a countedBy, countedByOrNull or std::span parameter}}
@_SwiftifyImport(.nonescaping(pointer: .param(1)), .cellSpan(pointer: .param(1)))
func noBounds(_ p: UnsafeMutablePointer<CInt>) {
}

// expected-error@+1{{cellSpan requires a countedBy, countedByOrNull or std::span parameter}}
@_SwiftifyImport(.sizedBy(pointer: .param(1), size: "len"), .nonescaping(pointer: .param(1)), .cellSpan(pointer: .param(1)))
func sizedBy(_ p: UnsafeMutableRawPointer, _ len: CInt) {
}

// expected-error@+1{{cellSpan requires a countedBy, countedByOrNull or std::span parameter}}
@_SwiftifyImport(.nonescaping(pointer: .param(3)), .cellSpan(pointer: .param(3)))
func outOfBounds(_ p: UnsafeMutablePointer<CInt>, _ len: CInt) {
}

// expected-error@+1{{cellSpan is not supported for the return value}}
@_SwiftifyImport(.countedBy(pointer: .return, count: "len"), .cellSpan(pointer: .return))
func onReturn(_ len: CInt) -> UnsafeMutablePointer<CInt> {
  unsafe UnsafeMutablePointer(bitPattern: 8)!
}

struct S {
  // expected-error@+1{{cellSpan is not supported for 'self'}}
  @_SwiftifyImport(.countedBy(pointer: .param(1), count: "len"), .cellSpan(pointer: .self))
  func onSelf(_ p: UnsafeMutablePointer<CInt>, _ len: CInt) {
  }
}

// expected-error@+2{{multiple cellSpan entries for .param(1)}}
@_SwiftifyImport(.countedBy(pointer: .param(1), count: "len"), .nonescaping(pointer: .param(1)),
                 .cellSpan(pointer: .param(1)), .cellSpan(pointer: .param(1)))
func duplicate(_ p: UnsafeMutablePointer<CInt>, _ len: CInt) {
}

// expected-error@+3{{cellSpan is not supported for a parameter with a lifetimeDependence}}
@_SwiftifyImport(.countedBy(pointer: .param(1), count: "len"), .countedBy(pointer: .return, count: "len"),
                 .lifetimeDependence(dependsOn: .param(1), pointer: .return, type: .copy),
                 .cellSpan(pointer: .param(1)))
func dependedOn(_ p: UnsafeMutablePointer<CInt>, _ len: CInt) -> UnsafeMutablePointer<CInt> {
  p
}

// expected-error@+3{{cellSpan is not supported for a parameter with a lifetimeDependence}}
@_SwiftifyImport(.countedBy(pointer: .param(1), count: "len"),
                 .lifetimeDependence(dependsOn: .param(2), pointer: .param(1), type: .borrow),
                 .cellSpan(pointer: .param(1)))
func dependent(_ p: UnsafeMutablePointer<CInt>, _ q: borrowing CInt, _ len: CInt) {
}
