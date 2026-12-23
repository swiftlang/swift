// RUN: %target-swift-frontend -parse-as-library -disable-availability-checking -enable-experimental-feature Lifetimes -emit-sil %s -o /dev/null -verify

// REQUIRES: optimized_stdlib
// REQUIRES: swift_feature_Lifetimes

// https://github.com/swiftlang/swift/issues/95797

struct View: ~Escapable {
  var x: Int

  @_lifetime(immortal)
  init(x: Int) { self.x = x }
}

struct SpanView: ~Escapable {
  var bytes: RawSpan

  @_noLocks
  @_lifetime(copy bytes)
  init(_ bytes: RawSpan) { self.bytes = bytes }
}

final class C {}

struct RefView: ~Escapable {
  var c: C

  @_lifetime(immortal)
  init(c: C) { self.c = c }
}

@_noLocks
func testCopyRawSpan(_ bytes: RawSpan) -> Int {
  let copy = bytes
  return copy.byteCount
}

@_noLocks
func testCreateSpanView(_ bytes: RawSpan) -> Int {
  let view = SpanView(bytes)
  return view.bytes.byteCount
}

@_noLocks
@_lifetime(copy v)
func testReturnCopy(_ v: View) -> View {
  v
}

@_noLocks
@_lifetime(dest: copy src)
func testAssign(_ dest: inout View, _ src: View) {
  dest = src
}

@_lifetime(dest: copy src)
func genericAssign<T: ~Escapable>(_ dest: inout T, _ src: T) {
  dest = src
}

@_noLocks
@_lifetime(dest: copy src)
func testGenericAssign(_ dest: inout View, _ src: View) {
  genericAssign(&dest, src)
}

@_noLocks
func testMutateCopy(_ v: View) -> Int {
  var copy = v
  copy.x = 1
  let other = copy
  return other.x
}

@_noAllocation
func testDestroy(_ v: consuming View) -> Int {
  v.x
}

@_noLocks
@_lifetime(copy v)
func testReturnCopyWithReference(_ v: RefView) -> RefView {
  v // expected-error {{this code performs reference counting operations which can cause locking}}
}
