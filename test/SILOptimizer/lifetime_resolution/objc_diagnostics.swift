// RUN: %target-swift-frontend -emit-sil -enable-lifetime-resolution -verify %s -o /dev/null

// REQUIRES: objc_interop

class C {}
func take(_ c: __owned C) {}

struct NC: ~Copyable {
  var c: C
  mutating func mutate() { c = C() }
}
func takeNC(_ x: consuming NC) {} // expected-note 4 {{consider making this parameter 'borrowing' if 'takeNC' does not need ownership of it}}
func useNC(_ x: borrowing NC) {}

var escapedBlock: @convention(block) () -> () = {}
func callEscapingBlock(_ f: @escaping @convention(block) () -> ()) { escapedBlock = f }
func callNonEscapingBlock(_ f: @convention(block) () -> ()) { f() }

//===----------------------------------------------------------------------===//
// Borrowed captures
//===----------------------------------------------------------------------===//

// Unlike a non-escaping Swift closure, the block's underlying closure captures `n` by value.
func blockCaptureBorrowedParam(_ n: borrowing NC) { // expected-note {{make 'n' a 'consuming' parameter to take ownership of it}}
  callNonEscapingBlock { useNC(n) } // expected-error {{borrowed 'n' cannot be captured by an escaping closure}}
}

func escapingBlockCaptureBorrowedParam(_ n: borrowing NC) { // expected-note {{make 'n' a 'consuming' parameter to take ownership of it}}
  callEscapingBlock { useNC(n) } // expected-error {{borrowed 'n' cannot be captured by an escaping closure}}
}

func blockCaptureLetAndConsume() {
  let n = NC(c: C())
  callNonEscapingBlock { // expected-note {{'n' is captured by this closure, which only borrows it}}
    takeNC(n) // expected-error {{'n' is borrowed and cannot be consumed}}
  }
}

// Unlike a non-escaping Swift closure, the non-escaping block consumes `n` to capture it.
func blockCaptureLetTwice() {
  let n = NC(c: C()) // expected-note {{'n' declared here with noncopyable type 'NC'}}
  callNonEscapingBlock { useNC(n) } // expected-note {{consumed here}}
  callEscapingBlock { useNC(n) } // expected-error {{'n' used after consume}}
}

func blockCaptureLet() {
  let n = NC(c: C())
  callNonEscapingBlock { useNC(n) }
}

func escapingBlockCaptureLet() {
  let n = NC(c: C())
  callEscapingBlock { useNC(n) }
}

func blockCaptureList() {
  let n = NC(c: C())
  callNonEscapingBlock { [n] in useNC(n) }
}

//===----------------------------------------------------------------------===//
// Mutable captures must be reinitialized before the closure returns
//===----------------------------------------------------------------------===//

func blockCaptureVarMutated() {
  var n = NC(c: C())
  callNonEscapingBlock { n.mutate() }
  callEscapingBlock { n.mutate() }
  useNC(n)
}

func blockCaptureNotReinitialized() {
  var x = NC(c: C()) // expected-note {{'x' declared here with noncopyable type 'NC'}}
  callNonEscapingBlock {
    takeNC(x) // expected-error {{missing reinitialization of closure capture 'x' after consume}}
  }
  x = NC(c: C())
  useNC(x)
}

func blockCaptureReinitialized() {
  var x = NC(c: C())
  callNonEscapingBlock {
    takeNC(x)
    x = NC(c: C())
  }
  useNC(x)
}

func escapingBlockCaptureNotReinitialized(_ x: consuming NC) { // expected-note {{'x' declared here with noncopyable type 'NC'}}
  callEscapingBlock {
    takeNC(x) // expected-error {{missing reinitialization of closure capture 'x' after consume}}
  }
}

// FIXME: This should probably be rejected, since dynamic exclusivity may not be
// guaranteed for a block invoked from ObjC.
func escapingBlockCaptureReinitialized(_ x: consuming NC) {
  callEscapingBlock {
    takeNC(x)
    x = NC(c: C())
  }
}

func blockCaptureInoutParam(_ n: inout NC) {
  callNonEscapingBlock { n.mutate() }
}

func blockCaptureInoutParamNotReinitialized(_ n: inout NC) { // expected-note {{'n' declared here with noncopyable type 'NC'}}
  callNonEscapingBlock {
    takeNC(n) // expected-error {{missing reinitialization of closure capture 'n' after consume}}
  }
}

func blockCaptureInoutParamReinitialized(_ n: inout NC) {
  callNonEscapingBlock {
    takeNC(n)
    n = NC(c: C())
  }
}

func blockCaptureCopyableConsumed(_ c: consuming C) {
  callNonEscapingBlock {
    take(c) // expected-error {{missing reinitialization of closure capture 'c' after consume}} // expected-note {{write 'copy c' to keep 'c' valid after this consume}}
  }
}

func blockCaptureCopyableExplicitCopy(_ c: consuming C) {
  callNonEscapingBlock { take(copy c) }
}
// RUN: %target-swift-frontend -enable-sil-opaque-values -emit-sil -enable-lifetime-resolution -verify %s -o /dev/null
