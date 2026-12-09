// RUN: %target-run-simple-swift(-enable-experimental-feature OnceFunctions) | %FileCheck %s
// RUN: %target-run-simple-swift(-enable-experimental-feature OnceFunctions -O -Xfrontend -sil-verify-all) | %FileCheck %s

// REQUIRES: executable_test
// REQUIRES: concurrency
// REQUIRES: concurrency_runtime
// REQUIRES: swift_feature_OnceFunctions

// UNSUPPORTED: back_deployment_runtime

// Executable tests of exactly-once and at-most-once functions that need
// concurrency.

// A closure with no captures, passed as a `nonisolated(nonsending)`
// exactly-once or at-most-once argument, keeps its execution semantics when it
// is thickened.

@inline(never)
nonisolated(nonsending) func runExactlyOnce<Return, Failure>(
  _ operation: nonisolated(nonsending) @once () async throws(Failure) -> Return
) async throws(Failure) -> Return {
  try await operation()
}

@inline(never)
nonisolated(nonsending) func runAtMostOnce<Return, Failure>(
  _ operation:
    nonisolated(nonsending) @callable(once) () async throws(Failure) -> Return
) async throws(Failure) -> Return {
  try await operation()
}

@inline(never)
func printOperation(_ name: String) { print("\(name) operation") }

@inline(never)
func testExactlyOnce() async {
  await runExactlyOnce { printOperation("exactly-once") }
}

@inline(never)
func testAtMostOnce() async {
  await runAtMostOnce { printOperation("at-most-once") }
}

// CHECK: exactly-once operation
await testExactlyOnce()
// CHECK-NEXT: at-most-once operation
await testAtMostOnce()

// An async exactly-once closure that consumes a capture destroys it once.

struct Resource: ~Copyable {
  let tag: String
  init(_ tag: String) { self.tag = tag }
  deinit { print("Resource(\(tag)) deinit") }
}

@inline(never)
func callAsync(_ f: @escaping @once () async -> Void) async {
  await f()
  print("called")
}

@inline(never)
func testCallAsyncConsuming(_ resource: consuming Resource) async {
  await callAsync { _ = consume resource }
}

await testCallAsyncConsuming(Resource("async"))
// CHECK-NEXT: Resource(async) deinit
// CHECK-NEXT: called

// Borrowing an `@isolated(any)` exactly-once closure to read its isolation
// doesn't call it or drop it.

@inline(never)
func isolation(
  _ f: borrowing @escaping @isolated(any) @once () async -> Void
) -> (any Actor)? {
  f.isolation
}

@MainActor func onMainActor() { print("called on main actor") }

func testBorrowedIsolation() async {
  let f: @isolated(any) @once () async -> Void = { @MainActor in
    onMainActor()
  }
  let actor = isolation(f)
  print("main actor: \(actor.map { $0 === MainActor.shared } ?? false)")
  await f()
}

await testBorrowedIsolation()
// CHECK-NEXT: main actor: true
// CHECK-NEXT: called on main actor

print("done")
// CHECK-NEXT: done
