// RUN: %target-swift-frontend -emit-sil -verify %s -o /dev/null \
// RUN:   -enable-experimental-feature BuiltinModule \
// RUN:   -enable-experimental-feature OnceFunctions

// REQUIRES: swift_feature_BuiltinModule
// REQUIRES: swift_feature_OnceFunctions

// The closure passed to Builtin.emplace is called exactly once, so it can
// consume its captures, including '@once' closures.

import Builtin

struct NC: ~Copyable {
  var value: Int
}

func consumeCapture(_ x: consuming NC) -> NC {
  Builtin.emplace { rawPtr in
    unsafe UnsafeMutablePointer<NC>(rawPtr).initialize(to: x)
  }
}

func callOnceCapture<E: Error>(
  _ body: @once (UnsafeMutablePointer<NC>) throws(E) -> Void
) throws(E) -> NC {
  try Builtin.emplace { (rawPtr) throws(E) -> () in
    try unsafe body(UnsafeMutablePointer<NC>(rawPtr))
  }
}

func take(_: consuming NC) {}

func consumeTwice(_ x: consuming NC) { // expected-error {{'x' consumed more than once}}
  let a: NC = Builtin.emplace { rawPtr in // expected-note {{consumed here}}
    unsafe UnsafeMutablePointer<NC>(rawPtr).initialize(to: x)
  }
  let b: NC = Builtin.emplace { rawPtr in // expected-note {{consumed again here}}
    unsafe UnsafeMutablePointer<NC>(rawPtr).initialize(to: x)
  }
  take(a)
  take(b)
}
