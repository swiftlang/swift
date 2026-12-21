// RUN: %target-run-simple-swift | %FileCheck %s
// RUN: %target-run-simple-swift(-O) | %FileCheck %s

// REQUIRES: executable_test
// REQUIRES: use_os_stdlib

// The runtime half of the exemptions that
// test/Sema/noncopyable_existential_casting_availability.swift pins down.
//
// Sema lets some casts out of non-'Copyable' values through at deployment
// targets whose runtime predates SE-0572, because the runtime that shipped
// already handles them:
//
// - A cast to a concrete 'Copyable' type. If it succeeds, the payload is that
//   'Copyable' type, so the copy the older runtime makes is legal. If it fails,
//   the runtime has dispatched on the payload's metadata without touching its
//   value, so nothing is copied or destroyed.
// - Borrowing `type(of:)`, which only reads metadata.
//
// This file requires `use_os_stdlib`, so it only runs when lit is invoked with
// `--param use_os_stdlib` and the OS runtime is loaded instead of the
// just-built one. It builds for lit's default deployment target, so a cast the
// older runtime can't handle would be rejected at compile time rather than
// tested here. The non-'Copyable' payloads count their deinits, so a copy or a
// destroy the older runtime shouldn't make shows up as a wrong count.

protocol P: ~Copyable {}

struct CP: P { var t: Int }

var deinits = 0

struct NC: P, ~Copyable {
  var t: Int
  deinit { deinits += 1 }
}

@inline(never)
func isCP(_ b: borrowing any P & ~Copyable) -> Bool { b is CP }

@inline(never)
func switchIsCP(_ b: borrowing any P & ~Copyable) -> Bool {
  switch b {
  case is CP: return true
  default: return false
  }
}

@inline(never)
func conditionalCP(_ b: consuming any P & ~Copyable) -> Int {
  if let c = b as? CP { return c.t }
  return -1
}

@inline(never)
func forcedCP(_ b: consuming any P & ~Copyable) -> Int { (b as! CP).t }

@inline(never)
func bindCP(_ b: consuming any P & ~Copyable) -> Int {
  if case let c as CP = b { return c.t }
  return -1
}

@inline(never)
func optionalBindCP(_ o: consuming (any P & ~Copyable)?) -> Int {
  if case .some(let c as CP) = o { return c.t }
  return -1
}

@inline(never)
func genericIsCP<T: ~Copyable>(_ t: borrowing T) -> Bool { t is CP }

@inline(never)
func isNCType(_ b: borrowing any P & ~Copyable) -> Bool {
  return type(of: b) == NC.self
}

// MARK: - A 'Copyable' payload: the casts succeed

print(isCP(CP(t: 1)))
// CHECK: true
print(switchIsCP(CP(t: 1)))
// CHECK-NEXT: true
print(conditionalCP(CP(t: 2)))
// CHECK-NEXT: 2
print(forcedCP(CP(t: 3)))
// CHECK-NEXT: 3
print(bindCP(CP(t: 4)))
// CHECK-NEXT: 4
print(optionalBindCP(CP(t: 5)))
// CHECK-NEXT: 5
print(genericIsCP(CP(t: 6)))
// CHECK-NEXT: true

// MARK: - A non-'Copyable' payload: the casts fail, and copy nothing

// A borrowing test leaves the payload alone. The `consume` keeps the box alive
// until after the count is read, and then destroys it exactly once.
do {
  let box: any P & ~Copyable = NC(t: 10)
  print(isCP(box), switchIsCP(box), genericIsCP(box), isNCType(box))
  // CHECK-NEXT: false false false true
  print(deinits)
  // CHECK-NEXT: 0
  _ = consume box
  print(deinits)
  // CHECK-NEXT: 1
}

// A consuming cast that fails still destroys the payload exactly once, before
// the callee returns.
deinits = 0
print(conditionalCP(NC(t: 11)), deinits)
// CHECK-NEXT: -1 1
print(bindCP(NC(t: 12)), deinits)
// CHECK-NEXT: -1 2
print(optionalBindCP(NC(t: 13)), deinits)
// CHECK-NEXT: -1 3

// A borrowed temporary is gone by the next statement.
print(genericIsCP(NC(t: 14)))
// CHECK-NEXT: false
print(deinits)
// CHECK-NEXT: 4
