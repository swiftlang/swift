// RUN: %empty-directory(%t)
// RUN: %target-build-swift -O -module-name main %s -o %t/a.out
// RUN: %target-codesign %t/a.out
// RUN: %target-run %t/a.out | %FileCheck %s --check-prefix=OUTPUT
// RUN: %target-build-swift -O -wmo -module-name main %s -o %t/a-wmo.out
// RUN: %target-codesign %t/a-wmo.out
// RUN: %target-run %t/a-wmo.out | %FileCheck %s --check-prefix=OUTPUT
// RUN: %target-build-swift -Osize -module-name main %s -o %t/a-size.out
// RUN: %target-codesign %t/a-size.out
// RUN: %target-run %t/a-size.out | %FileCheck %s --check-prefix=OUTPUT
// RUN: %target-swift-frontend -O -module-name main -emit-sil %s | %FileCheck %s --check-prefix=SIL

// REQUIRES: executable_test
// REQUIRES: optimized_stdlib

// End-to-end tests for objects that escape their function, which StackPromotion
// must leave on the heap.
//
// Each function lets an object escape in a different way. After all of them
// have returned, scribble() overwrites the stack where their frames were, and
// then the escaped objects are read. An object that was wrongly put on the
// stack would show garbage or crash. The SIL checks verify that each object is
// not promoted.
//
// See stack_promotion_execution.swift for objects that are promoted.

var events: [String] = []

final class Tracked {
  var x: Int
  var tag: String
  init(_ x: Int) { self.x = x; self.tag = "t\(x)" }
  deinit { events.append("deinit \(x)") }
}

@inline(never) func look(_ t: Tracked) -> Int { t.x }

// Overwrites the part of the stack that the test functions used.
@inline(never) func scribble(_ depth: Int) -> Int {
  var buf = (-1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1)
  withUnsafeMutableBytes(of: &buf) { p in
    for i in 0..<p.count { p[i] = 0xAB }
  }
  if depth == 0 { return buf.0 }
  return scribble(depth - 1) &+ buf.15
}

var global: Tracked?
var globalArray: [Tracked] = []
var globalClosure: (() -> Int)?
var globalAny: AnyObject?
weak var globalWeak: Tracked?

// SIL-LABEL: sil hidden [noinline] @$s4main8toGlobalyySiF :
// SIL-NOT:     [stack]
// SIL:       } // end sil function '$s4main8toGlobalyySiF'
@inline(never) func toGlobal(_ n: Int) {
  let t = Tracked(n)
  _ = look(t)
  global = t
}

// SIL-LABEL: sil hidden [noinline] @$s4main13toGlobalArrayyySiF :
// SIL-NOT:     [stack] $Tracked
// SIL:       } // end sil function '$s4main13toGlobalArrayyySiF'
@inline(never) func toGlobalArray(_ n: Int) {
  let t = Tracked(n)
  _ = look(t)
  globalArray.append(t)
}

// SIL-LABEL: sil hidden [noinline] @$s4main9toClosureyySiF :
// SIL-NOT:     [stack]
// SIL:       } // end sil function '$s4main9toClosureyySiF'
@inline(never) func toClosure(_ n: Int) {
  let t = Tracked(n)
  _ = look(t)
  globalClosure = { t.x * 2 }
}

// SIL-LABEL: sil hidden [noinline] @$s4main8returnedyAA7TrackedCSiF :
// SIL-NOT:     [stack]
// SIL:       } // end sil function '$s4main8returnedyAA7TrackedCSiF'
@inline(never) func returned(_ n: Int) -> Tracked {
  let t = Tracked(n)
  _ = look(t)
  return t
}

@inline(never) func store(_ t: Tracked) { globalArray.append(t) }
// SIL-LABEL: sil hidden [noinline] @$s4main9viaCalleeyySiF :
// SIL-NOT:     [stack]
// SIL:       } // end sil function '$s4main9viaCalleeyySiF'
@inline(never) func viaCallee(_ n: Int) {
  let t = Tracked(n)
  _ = look(t)
  store(t)
}

// The container does not escape and can be promoted, but its deinit publishes
// its content, so the content must not be promoted.
final class Publisher {
  var t: Tracked
  init(_ t: Tracked) { self.t = t }
  deinit { globalArray.append(t) }
}
@inline(never) func lookPublisher(_ p: Publisher) -> Int { p.t.x }
// SIL-LABEL: sil hidden [noinline] @$s4main18viaContainerDeinityS2iF :
// SIL-NOT:     [stack] $Tracked
// SIL:       } // end sil function '$s4main18viaContainerDeinityS2iF'
@inline(never) func viaContainerDeinit(_ n: Int) -> Int {
  let p = Publisher(Tracked(n))
  return lookPublisher(p)
}

// SIL-LABEL: sil hidden [noinline] @$s4main7toInoutyySi_AA7TrackedCSgztF :
// SIL-NOT:     [stack]
// SIL:       } // end sil function '$s4main7toInoutyySi_AA7TrackedCSgztF'
@inline(never) func toInout(_ n: Int, _ out: inout Tracked?) {
  let t = Tracked(n)
  _ = look(t)
  out = t
}

struct Wrapped: Error { var t: Tracked }
// SIL-LABEL: sil hidden [noinline] @$s4main7throweryS2iKF :
// SIL-NOT:     [stack]
// SIL:       } // end sil function '$s4main7throweryS2iKF'
@inline(never) func thrower(_ n: Int) throws -> Int {
  let t = Tracked(n)
  if look(t) > 0 { throw Wrapped(t: t) }
  return 0
}

final class SelfRegistering {
  static var all: [SelfRegistering] = []
  var x: Int
  @inline(never) init(_ x: Int) {
    self.x = x
    SelfRegistering.all.append(self)
  }
}
// SIL-LABEL: sil hidden [noinline] @$s4main15selfRegisteringyS2iF :
// SIL-NOT:     [stack]
// SIL:       } // end sil function '$s4main15selfRegisteringyS2iF'
@inline(never) func selfRegistering(_ n: Int) -> Int {
  let s = SelfRegistering(n)
  return s.x
}

final class Registrar {
  static var all: [Registrar] = []
  var x: Int
  init(_ x: Int) { self.x = x }
  @inline(never) func register() { Registrar.all.append(self) }
}
// SIL-LABEL: sil hidden [noinline] @$s4main14registerMethodyS2iF :
// SIL-NOT:     [stack]
// SIL:       } // end sil function '$s4main14registerMethodyS2iF'
@inline(never) func registerMethod(_ n: Int) -> Int {
  let r = Registrar(n)
  r.register()
  return r.x
}

// SIL-LABEL: sil hidden [noinline] @$s4main9fromDeferyS2iF :
// SIL-NOT:     [stack]
// SIL:       } // end sil function '$s4main9fromDeferyS2iF'
@inline(never) func fromDefer(_ n: Int) -> Int {
  let t = Tracked(n)
  defer { global = t }
  return look(t)
}

// SIL-LABEL: sil hidden [noinline] @$s4main11asAnyObjectyySiF :
// SIL-NOT:     [stack]
// SIL:       } // end sil function '$s4main11asAnyObjectyySiF'
@inline(never) func asAnyObject(_ n: Int) {
  let t = Tracked(n)
  _ = look(t)
  globalAny = t
}

var unmanaged: Unmanaged<Tracked>?
// SIL-LABEL: sil hidden [noinline] @$s4main12viaUnmanagedyySiF :
// SIL-NOT:     [stack]
// SIL:       } // end sil function '$s4main12viaUnmanagedyySiF'
@inline(never) func viaUnmanaged(_ n: Int) {
  let t = Tracked(n)
  _ = look(t)
  unmanaged = Unmanaged.passRetained(t)
}

// SIL-LABEL: sil hidden [noinline] @$s4main15inReturnedArrayySayAA7TrackedCGSiF :
// SIL-NOT:     [stack]
// SIL:       } // end sil function '$s4main15inReturnedArrayySayAA7TrackedCGSiF'
@inline(never) func inReturnedArray(_ n: Int) -> [Tracked] {
  let t = Tracked(n)
  _ = look(t)
  var a: [Tracked] = []
  a.append(t)
  return a
}

// A weak reference outlives the object. It must read as nil afterwards.
// SIL-LABEL: sil hidden [noinline] @$s4main12toWeakGlobalyS2iF :
// SIL-NOT:     [stack]
// SIL:       } // end sil function '$s4main12toWeakGlobalyS2iF'
@inline(never) func toWeakGlobal(_ n: Int) -> Int {
  let t = Tracked(n)
  globalWeak = t
  return look(t)
}

final class Holder {
  var t: Tracked?
}
var holders: [Holder] = []
// SIL-LABEL: sil hidden [noinline] @$s4main8viaOuteryySiF :
// SIL-NOT:     [stack]
// SIL:       } // end sil function '$s4main8viaOuteryySiF'
@inline(never) func viaOuter(_ n: Int) {
  let h = Holder()
  let t = Tracked(n)
  h.t = t
  holders.append(h)
}

// SIL-LABEL: sil hidden [noinline] @$s4main9oneBranchyS2iF :
// SIL-NOT:     [stack]
// SIL:       } // end sil function '$s4main9oneBranchyS2iF'
@inline(never) func oneBranch(_ n: Int) -> Int {
  let t = Tracked(n)
  if n > 5 { global = t }
  return look(t)
}

// SIL-LABEL: sil hidden [noinline] @$s4main6inLoopyS2iF :
// SIL-NOT:     [stack]
// SIL:       } // end sil function '$s4main6inLoopyS2iF'
@inline(never) func inLoop(_ n: Int) -> Int {
  var s = 0
  for i in 0..<n {
    let t = Tracked(100 + i)
    s += look(t)
    if i == n - 2 { global = t }
  }
  return s
}

toGlobal(1)
let savedGlobal = global
toGlobalArray(2)
toClosure(3)
let r4 = returned(4)
viaCallee(5)
let r6 = viaContainerDeinit(6)
var r7: Tracked?
toInout(7, &r7)
var r8: Tracked?
do { _ = try thrower(8) } catch let w as Wrapped { r8 = w.t } catch {}
let r9 = selfRegistering(9)
let r10 = registerMethod(10)
let r11 = fromDefer(11)
let saved11 = global
asAnyObject(12)
viaUnmanaged(13)
let r14 = inReturnedArray(14)
let r15 = toWeakGlobal(15)
viaOuter(16)
global = nil
let r17a = oneBranch(3)
let r17b = oneBranch(17)
let saved17 = global
let r18 = inLoop(4)
let saved18 = global
global = nil

_ = scribble(50)

// OUTPUT: global: 1 t1
print("global:", savedGlobal!.x, savedGlobal!.tag)
// OUTPUT: globalArray: ["2 t2", "5 t5", "6 t6"]
print("globalArray:", globalArray.map { "\($0.x) \($0.tag)" })
// OUTPUT: closure: 6
print("closure:", globalClosure!())
// OUTPUT: returned: 4 t4
print("returned:", r4.x, r4.tag)
// OUTPUT: container: 6
print("container:", r6)
// OUTPUT: inout: 7 t7
print("inout:", r7!.x, r7!.tag)
// OUTPUT: thrown: 8 t8
print("thrown:", r8!.x, r8!.tag)
// OUTPUT: selfRegistering: 9 [9]
print("selfRegistering:", r9, SelfRegistering.all.map { $0.x })
// OUTPUT: registerMethod: 10 [10]
print("registerMethod:", r10, Registrar.all.map { $0.x })
// OUTPUT: defer: 11 11 t11
print("defer:", r11, saved11!.x, saved11!.tag)
// OUTPUT: anyObject: 12 t12
print("anyObject:", (globalAny as! Tracked).x, (globalAny as! Tracked).tag)
// OUTPUT: unmanaged: 13 t13
print("unmanaged:", unmanaged!.takeUnretainedValue().x, unmanaged!.takeUnretainedValue().tag)
// OUTPUT: returnedArray: ["14 t14"]
print("returnedArray:", r14.map { "\($0.x) \($0.tag)" })
// OUTPUT: weakGlobal: 15 true
print("weakGlobal:", r15, globalWeak == nil)
// OUTPUT: outer: ["16 t16"]
print("outer:", holders.map { "\($0.t!.x) \($0.t!.tag)" })
// OUTPUT: oneBranch: 3 17 17 t17
print("oneBranch:", r17a, r17b, saved17!.x, saved17!.tag)
// OUTPUT: inLoop: 406 102 t102
print("inLoop:", r18, saved18!.x, saved18!.tag)
// The objects that did not escape, or were released by `global = nil`.
// OUTPUT: events: ["deinit 100", "deinit 101", "deinit 103", "deinit 15", "deinit 3"]
print("events:", events.sorted())
// RUN: %target-swift-frontend -enable-sil-opaque-values -O -module-name main -emit-sil %s > /dev/null
