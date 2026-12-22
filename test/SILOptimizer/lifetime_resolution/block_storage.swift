// RUN: %target-swift-frontend %s -emit-sil -enable-lifetime-resolution -sil-verify-all

// REQUIRES: objc_interop

// TODO: once we fix the issues with -sil-verify-all after emitting diagnostics under LifetimeResolution, merge these
// test cases into the general objc_diagnostics file.

class C {
  var counter = 0
  func foo() {}
}

func escaping(_ b: @escaping @convention(block) () -> ()) {}
func nonescaping(_ b: @convention(block) () -> ()) {}

func capture(_ c: C) {
  escaping { c.foo() }
}

func noCapture() {
  escaping { }
}

func mutableNonEscapeCapture() {
  var x = 0
  nonescaping { x += 1 }
  _ = x
}

func mutableClassCapture() {
  var c = C()
  escaping { c.counter += 1 }
  _ = c.counter
}

struct NC: ~Copyable {
  var x = 0
  mutating func mutate() { x += 1 }
}

// The legacy move checker rejected this capture.
func mutableInoutNCCapture(_ n: inout NC) {
  nonescaping { n.mutate() }
}
// RUN: %target-swift-frontend -enable-sil-opaque-values %s -emit-sil -enable-lifetime-resolution -sil-verify-all
