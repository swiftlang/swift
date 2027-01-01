// RUN: %target-run-simple-swift(-enable-experimental-feature OnceFunctions) | %FileCheck %s
// RUN: %target-run-simple-swift(-enable-experimental-feature OnceFunctions -O -Xfrontend -sil-verify-all) | %FileCheck %s

// REQUIRES: executable_test
// REQUIRES: swift_feature_OnceFunctions

// A once closure that consumes a value of a noncopyable generic type captures
// it `@in`, and its on-stack context owns it. Specializing the generic
// function for a copyable type must not change that: the value is destroyed
// exactly once, whether or not the closure is called.

final class Tracked {
  let tag: String
  init(_ tag: String) { self.tag = tag }
  deinit { print("Tracked(\(tag)) deinit") }
}

func consumeIt<T: ~Copyable>(_ value: consuming T) {
  print("consumed")
}

@inline(never)
func callOnce(_ body: consuming @once () -> Void) { body() }

@inline(never)
func maybeCall(_ call: Bool, _ body: @callable(once) () -> Void) {
  if call { body() }
}

func callCapturing<T: ~Copyable>(_ value: consuming T) {
  callOnce { consumeIt(value) }
}

func maybeCallCapturing<T: ~Copyable>(_ call: Bool, _ value: consuming T) {
  maybeCall(call) { consumeIt(value) }
}

// CHECK: consumed
// CHECK-NEXT: Tracked(a) deinit
callCapturing(Tracked("a"))
print("--")

// CHECK-LABEL: --
// CHECK-NEXT: consumed
// CHECK-NEXT: Tracked(b) deinit
maybeCallCapturing(true, Tracked("b"))
print("--")

// The context destroys the value of a closure that isn't called.
// CHECK-LABEL: --
// CHECK-NEXT: Tracked(c) deinit
// CHECK-NEXT: done
maybeCallCapturing(false, Tracked("c"))
print("done")
