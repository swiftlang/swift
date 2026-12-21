// RUN: %swift -typecheck %s -verify -target wasm32-unknown-wasip3 -disable-objc-interop -parse-stdlib
// RUN: %swift-ide-test -test-input-complete -source-filename %s -target wasm32-unknown-wasip3

// expected-warning@<unknown> * {{libc not found for 'wasm32-unknown-wasip3'; C stdlib may be unavailable}}

#if os(WASIp1) || os(WASIp2)
// This block should not be type checked.
let i: Int = "Hello"
#endif

#if arch(wasm32) && os(WASI) && _runtime(_Native) && _endian(little) && _pointerBitWidth(_32)
#if _hasAtomicBitWidth(_8) && _hasAtomicBitWidth(_16) && _hasAtomicBitWidth(_32) && _hasAtomicBitWidth(_64)
class C {}
var x = C()
#endif
#endif
var y = x

#if os(WASI) && os(WASIp3)
func hasWASIp3() { }
#endif
hasWASIp3()
