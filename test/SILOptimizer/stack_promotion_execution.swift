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
// RUN: %target-swift-frontend -O -module-name main -emit-ir %s | %FileCheck %s --check-prefix=IR

// REQUIRES: executable_test
// REQUIRES: optimized_stdlib

// End-to-end tests for stack-promoted objects.
//
// Each function allocates an object that StackPromotion puts on the stack.
// The run lines check that the program behaves as if the object were on the
// heap: its stored properties hold their values, its deinit runs exactly once,
// and it has run by the time the function returns.
//
// The SIL checks make sure that each object is still promoted, so that the run
// lines keep testing what they are meant to. A failing SIL check means that the
// optimizer changed, not necessarily that something is broken. In that case
// adjust the function so that the object is promoted again.
//
// See stack_promotion_bare_objects.swift for objects whose header is stripped.

var events: [String] = []

@inline(never) func isOdd(_ i: Int) -> Bool { i & 1 == 1 }
@inline(never) func opaque<T>(_ x: T) -> T { x }

final class Tracked {
  var x: Int
  init(_ x: Int) { self.x = x }
  deinit { events.append("deinit \(x)") }
}

@inline(never) func look(_ t: Tracked) -> Int { t.x }

// SIL-LABEL: sil hidden [noinline] @$s4main5basicyS2iF :
// SIL:         alloc_ref [stack] $Tracked
// SIL:         dealloc_stack_ref
// SIL:       } // end sil function '$s4main5basicyS2iF'
// IR-LABEL:  define {{.*}} @"$s4main5basicyS2iF"(
// IR:          call {{.*}} @swift_initStackObject(
// IR:        {{^}}}
@inline(never) func basic(_ n: Int) -> Int {
  let t = Tracked(n)
  return look(t)
}

// The lifetime ends on both paths of a branch.
// SIL-LABEL: sil hidden [noinline] @$s4main6branchyS2iF :
// SIL:         alloc_ref [stack] $Tracked
// SIL:       } // end sil function '$s4main6branchyS2iF'
@inline(never) func branch(_ n: Int) -> Int {
  let t = Tracked(n)
  if isOdd(n) {
    return look(t) + 1
  } else {
    return look(t) - 1
  }
}

// The lifetime ends on four paths.
// SIL-LABEL: sil hidden [noinline] @$s4main11switchPathsyS2iF :
// SIL:         alloc_ref [stack] $Tracked
// SIL:       } // end sil function '$s4main11switchPathsyS2iF'
@inline(never) func switchPaths(_ n: Int) -> Int {
  let t = Tracked(n)
  switch n % 4 {
  case 0: return look(t)
  case 1: return look(t) * 2
  case 2: return -look(t)
  default: return 0
  }
}

// SIL-LABEL: sil hidden [noinline] @$s4main10guardEarlyyS2iSgF :
// SIL:         alloc_ref [stack] $Tracked
// SIL:       } // end sil function '$s4main10guardEarlyyS2iSgF'
@inline(never) func guardEarly(_ n: Int?) -> Int {
  let t = Tracked(n ?? -1)
  guard let n = n else { return look(t) }
  return look(t) + n
}

// A new object in every iteration, reusing the same stack slot.
// SIL-LABEL: sil hidden [noinline] @$s4main8eachIteryS2iF :
// SIL:         alloc_ref [stack] $Tracked
// SIL:       } // end sil function '$s4main8eachIteryS2iF'
@inline(never) func eachIter(_ n: Int) -> Int {
  var s = 0
  for i in 0..<n {
    let t = Tracked(i)
    s += look(t)
  }
  return s
}

// Nested loops with continue and break out of the outer loop.
// SIL-LABEL: sil hidden [noinline] @$s4main11loopControlyS2iF :
// SIL:         alloc_ref [stack] $Tracked
// SIL:       } // end sil function '$s4main11loopControlyS2iF'
@inline(never) func loopControl(_ n: Int) -> Int {
  var s = 0
  outer: for i in 0..<n {
    let t = Tracked(i)
    for j in 0..<n {
      if j > look(t) { continue outer }
      if i + j > 6 { break outer }
      s += j
    }
  }
  return s
}

// A small function that allocates, inlined into a loop.
@inline(__always) func allocAndLook(_ i: Int) -> Int {
  let t = Tracked(i)
  return look(t)
}
// SIL-LABEL: sil hidden [noinline] @$s4main11inlinedLoopyS2iF :
// SIL:         alloc_ref [stack] $Tracked
// SIL:       } // end sil function '$s4main11inlinedLoopyS2iF'
@inline(never) func inlinedLoop(_ n: Int) -> Int {
  var s = 0
  for i in 0..<n { s += allocAndLook(i) }
  return s
}

// Each recursive call has its own stack-promoted object.
// SIL-LABEL: sil hidden [noinline] @$s4main9recursiveyS2iF :
// SIL:         alloc_ref [stack] $Tracked
// SIL:       } // end sil function '$s4main9recursiveyS2iF'
@inline(never) func recursive(_ n: Int) -> Int {
  if n == 0 { return 0 }
  let t = Tracked(n)
  return look(t) * 10 + recursive(n - 1)
}

struct E: Error { var code: Int }
@inline(never) func mayThrow(_ t: Tracked) throws -> Int {
  if t.x < 0 { throw E(code: t.x) }
  return t.x
}

// The lifetime ends on the normal and the error path of a call.
// SIL-LABEL: sil hidden [noinline] @$s4main8catchingyS2iF :
// SIL:         alloc_ref [stack] $Tracked
// SIL:       } // end sil function '$s4main8catchingyS2iF'
@inline(never) func catching(_ n: Int) -> Int {
  let t = Tracked(n)
  do {
    return try mayThrow(t)
  } catch let e as E {
    return e.code * 10
  } catch {
    return 0
  }
}

enum TypedError: Error { case bad(Int) }
@inline(never) func typedThrow(_ t: Tracked) throws(TypedError) -> Int {
  if t.x > 5 { throw .bad(t.x) }
  return t.x
}

// SIL-LABEL: sil hidden [noinline] @$s4main10typedCatchyS2iF :
// SIL:         alloc_ref [stack] $Tracked
// SIL:       } // end sil function '$s4main10typedCatchyS2iF'
@inline(never) func typedCatch(_ n: Int) -> Int {
  let t = Tracked(n)
  do {
    return try typedThrow(t)
  } catch {
    switch error {
    case .bad(let v): return -v
    }
  }
}

// The object is used by a defer block, after the return value is computed.
// SIL-LABEL: sil hidden [noinline] @$s4main9deferUseryS2iF :
// SIL:         alloc_ref [stack] $Tracked
// SIL:       } // end sil function '$s4main9deferUseryS2iF'
@inline(never) func deferUser(_ n: Int) -> Int {
  let t = Tracked(n)
  defer { events.append("defer \(look(t))") }
  return look(t) + 1
}

// SIL-LABEL: sil hidden [noinline] @$s4main7closureyS2iF :
// SIL:         alloc_ref [stack] $Tracked
// SIL:       } // end sil function '$s4main7closureyS2iF'
@inline(never) func callIt(_ f: () -> Int) -> Int { f() }
@inline(never) func closure(_ n: Int) -> Int {
  let t = Tracked(n)
  return callIt { t.x * 3 }
}

// SIL-LABEL: sil hidden [noinline] @$s4main16extendedLifetimeyS2iF :
// SIL:         alloc_ref [stack] $Tracked
// SIL:       } // end sil function '$s4main16extendedLifetimeyS2iF'
@inline(never) func extendedLifetime(_ n: Int) -> Int {
  let t = Tracked(n)
  return withExtendedLifetime(t) { look(t) * 2 }
}

// SIL-LABEL: sil hidden [noinline] @$s4main7keyPathyS2iF :
// SIL:         alloc_ref [stack] $Tracked
// SIL:       } // end sil function '$s4main7keyPathyS2iF'
@inline(never) func keyPath(_ n: Int) -> Int {
  let t = Tracked(n)
  return t[keyPath: \Tracked.x]
}

// A stack-promoted object is uniquely referenced.
// SIL-LABEL: sil hidden [noinline] @$s4main6uniqueySbSiF :
// SIL:         alloc_ref [stack] $Tracked
// SIL:       } // end sil function '$s4main6uniqueySbSiF'
@inline(never) func unique(_ n: Int) -> Bool {
  var t = Tracked(n)
  return isKnownUniquelyReferenced(&t)
}

// A promoted object holding another promoted object.
final class Outer {
  var inner: Tracked
  init(_ i: Tracked) { inner = i }
  deinit { events.append("deinit Outer") }
}
@inline(never) func lookOuter(_ o: Outer) -> Int { o.inner.x }
// SIL-LABEL: sil hidden [noinline] @$s4main6nestedyS2iF :
// SIL-DAG:     alloc_ref [stack] $Tracked
// SIL-DAG:     alloc_ref [stack] $Outer
// SIL:       } // end sil function '$s4main6nestedyS2iF'
@inline(never) func nested(_ n: Int) -> Int {
  let o = Outer(Tracked(n))
  return lookOuter(o)
}

// The object lives in a struct that is mutated in place by a callee.
struct Pair {
  var t: Tracked
  var k: Int
}
@inline(never) func bump(_ p: inout Pair) { p.k += p.t.x }
// SIL-LABEL: sil hidden [noinline] @$s4main9inoutPairyS2iF :
// SIL:         alloc_ref [stack] $Tracked
// SIL:       } // end sil function '$s4main9inoutPairyS2iF'
@inline(never) func inoutPair(_ n: Int) -> Int {
  var p = Pair(t: Tracked(n), k: 1)
  bump(&p)
  bump(&p)
  return p.k
}

final class GenericBox<T> {
  var v: T
  init(_ v: T) { self.v = v }
  deinit { events.append("deinit GenericBox \(v)") }
}
@inline(never) func lookGeneric<T>(_ b: GenericBox<T>) -> T { b.v }

// Generic class instances, allocated in specializations of a generic function.
// SIL-LABEL: sil shared [noinline] @$s4main7genericyxxlFSS_Tg5 :
// SIL:         alloc_ref [stack] $GenericBox<String>
// SIL:       } // end sil function '$s4main7genericyxxlFSS_Tg5'
// SIL-LABEL: sil shared [noinline] @$s4main7genericyxxlFSi_Tg5 :
// SIL:         alloc_ref [stack] $GenericBox<Int>
// SIL:       } // end sil function '$s4main7genericyxxlFSi_Tg5'
@inline(never) func generic<T>(_ v: T) -> T {
  let b = GenericBox(v)
  return lookGeneric(b)
}

// A deinit that forms a weak reference to self. The runtime stores nil
// because the object is deiniting, so no weak reference to the stack object
// is created.
final class WeakSelf {
  static weak var last: WeakSelf?
  var x: Int
  init(_ x: Int) { self.x = x }
  deinit {
    WeakSelf.last = self
    events.append("deinit WeakSelf \(x) \(WeakSelf.last == nil)")
  }
}
@inline(never) func lookWeakSelf(_ w: WeakSelf) -> Int { w.x }
// SIL-LABEL: sil hidden [noinline] @$s4main12weakSelfInityS2iF :
// SIL:         alloc_ref [stack] $WeakSelf
// SIL:       } // end sil function '$s4main12weakSelfInityS2iF'
@inline(never) func weakSelfInit(_ n: Int) -> Int {
  let w = WeakSelf(n)
  return lookWeakSelf(w)
}

// An object that is too big for the stack: its 1024 bytes of stored properties
// alone reach the default limit of -stack-promotion-limit. StackPromotion marks
// it, but IRGen allocates it on the heap.
typealias Row = (Int64, Int64, Int64, Int64, Int64, Int64, Int64, Int64,
                 Int64, Int64, Int64, Int64, Int64, Int64, Int64, Int64)
let zeroRow: Row = (0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0)
final class Big {
  var a = zeroRow, b = zeroRow, c = zeroRow, d = zeroRow
  var e = zeroRow, f = zeroRow, g = zeroRow, h = zeroRow
  var tag: Int
  init(_ t: Int) { tag = t }
  deinit { events.append("deinit Big \(tag)") }
}
@inline(never) func lookBig(_ b: Big) -> Int { b.tag + Int(b.h.15) }
// SIL-LABEL: sil hidden [noinline] @$s4main9tooBigForyS2iF :
// SIL:         alloc_ref [stack] $Big
// SIL:       } // end sil function '$s4main9tooBigForyS2iF'
// IR-LABEL:  define {{.*}} @"$s4main9tooBigForyS2iF"(
// IR-NOT:      @swift_initStackObject
// IR:          call {{.*}} @swift_allocObject(
// IR-NOT:      @swift_initStackObject
// IR:        {{^}}}
@inline(never) func tooBigFor(_ n: Int) -> Int {
  let b = Big(n)
  b.h.15 = Int64(n)
  return lookBig(b)
}

// Several objects in one function. The small ones are allocated on the stack,
// the big one on the heap.
// SIL-LABEL: sil hidden [noinline] @$s4main11manyObjectsyS2iF :
// SIL:         alloc_ref [stack] $Tracked
// SIL:         alloc_ref [stack] $Big
// SIL:         alloc_ref [stack] $Tracked
// SIL:       } // end sil function '$s4main11manyObjectsyS2iF'
// IR-LABEL:  define {{.*}} @"$s4main11manyObjectsyS2iF"(
// IR:          call {{.*}} @swift_initStackObject(
// IR:          call {{.*}} @swift_allocObject(
// IR:        {{^}}}
@inline(never) func manyObjects(_ n: Int) -> Int {
  let t1 = Tracked(n + 1), t2 = Tracked(n + 2), t3 = Tracked(n + 3)
  let b = Big(n + 10)
  let t4 = Tracked(n + 4), t5 = Tracked(n + 5)
  return look(t1) + look(t2) + look(t3) + lookBig(b) + look(t4) + look(t5)
}

// Array literals: the array buffer is promoted.
// SIL-LABEL: sil hidden [noinline] @$s4main12arrayLiteralyS2i_SitF :
// SIL:         alloc_ref{{.*}} [stack] [tail_elems $Int
// SIL:       } // end sil function '$s4main12arrayLiteralyS2i_SitF'
@inline(never) func arrayLiteral(_ i: Int, _ x: Int) -> Int {
  let a = [x, x + 1, x + 2, x + 3]
  return a[i]
}

// SIL-LABEL: sil hidden [noinline] @$s4main12arrayOfClassyS2iF :
// SIL:         alloc_ref{{.*}} [stack] [tail_elems $Tracked
// SIL:       } // end sil function '$s4main12arrayOfClassyS2iF'
@inline(never) func arrayOfClass(_ i: Int) -> Int {
  let a = [Tracked(10), Tracked(20), Tracked(30)]
  return a[i].x
}

// SIL-LABEL: sil hidden [noinline] @$s4main13arrayOfStringySSSiF :
// SIL:         alloc_ref{{.*}} [stack] [tail_elems $String
// SIL:       } // end sil function '$s4main13arrayOfStringySSSiF'
@inline(never) func arrayOfString(_ i: Int) -> String {
  let a = ["a", "b\(i)", "c"]
  return a[i]
}

// The stack buffer is uniquely referenced, so it is mutated in place.
// SIL-LABEL: sil hidden [noinline] @$s4main11arrayMutateyS2iF :
// SIL:         alloc_ref{{.*}} [stack] [tail_elems $Int
// SIL:       } // end sil function '$s4main11arrayMutateyS2iF'
@inline(never) func arrayMutate(_ i: Int) -> Int {
  var a = [1, 2, 3, 4]
  a[i] = 100
  return a[0] + a[1] + a[2] + a[3]
}

// An array literal in a loop, read on two paths. The indices are not
// constant, so that the optimizer can't replace the elements with SSA values.
// SIL-LABEL: sil hidden [noinline] @$s4main9arrayLoopyS2iF :
// SIL:         alloc_ref{{.*}} [stack] [tail_elems $Int
// SIL:       } // end sil function '$s4main9arrayLoopyS2iF'
@inline(never) func arrayLoop(_ n: Int) -> Int {
  var s = 0
  for i in 0..<n {
    let a = [i, i * 2, i * 3]
    if isOdd(i) { s += a[i % 3] } else { s += a[(i + 1) % 3] }
  }
  return s
}

// Prints the result and the deinit events of one test. The events are sorted
// because the order of independent deinits is not specified.
func run(_ name: String, _ f: () -> Any) {
  events = []
  let r = f()
  print("\(name): \(r) \(events.sorted())")
}

// OUTPUT: basic: 1 ["deinit 1"]
run("basic") { basic(1) }
// OUTPUT: branch: 4 ["deinit 3"]
run("branch") { branch(3) }
// OUTPUT: branch: 3 ["deinit 4"]
run("branch") { branch(4) }
// OUTPUT: switchPaths: 4 ["deinit 4"]
run("switchPaths") { switchPaths(4) }
// OUTPUT: switchPaths: 10 ["deinit 5"]
run("switchPaths") { switchPaths(5) }
// OUTPUT: switchPaths: -6 ["deinit 6"]
run("switchPaths") { switchPaths(6) }
// OUTPUT: switchPaths: 0 ["deinit 7"]
run("switchPaths") { switchPaths(7) }
// OUTPUT: guardEarly: -1 ["deinit -1"]
run("guardEarly") { guardEarly(nil) }
// OUTPUT: guardEarly: 6 ["deinit 3"]
run("guardEarly") { guardEarly(3) }
// OUTPUT: eachIter: 3 ["deinit 0", "deinit 1", "deinit 2"]
run("eachIter") { eachIter(3) }
// OUTPUT: loopControl: 13 ["deinit 0", "deinit 1", "deinit 2", "deinit 3", "deinit 4"]
run("loopControl") { loopControl(5) }
// OUTPUT: inlinedLoop: 6 ["deinit 0", "deinit 1", "deinit 2", "deinit 3"]
run("inlinedLoop") { inlinedLoop(4) }
// OUTPUT: recursive: 60 ["deinit 1", "deinit 2", "deinit 3"]
run("recursive") { recursive(3) }
// OUTPUT: catching: 3 ["deinit 3"]
run("catching") { catching(3) }
// OUTPUT: catching: -30 ["deinit -3"]
run("catching") { catching(-3) }
// OUTPUT: typedCatch: 3 ["deinit 3"]
run("typedCatch") { typedCatch(3) }
// OUTPUT: typedCatch: -9 ["deinit 9"]
run("typedCatch") { typedCatch(9) }
// OUTPUT: deferUser: 5 ["defer 4", "deinit 4"]
run("deferUser") { deferUser(4) }
// OUTPUT: closure: 33 ["deinit 11"]
run("closure") { closure(11) }
// OUTPUT: extendedLifetime: 20 ["deinit 10"]
run("extendedLifetime") { extendedLifetime(10) }
// OUTPUT: keyPath: 5 ["deinit 5"]
run("keyPath") { keyPath(5) }
// OUTPUT: unique: true ["deinit 6"]
run("unique") { unique(6) }
// OUTPUT: nested: 5 ["deinit 5", "deinit Outer"]
run("nested") { nested(5) }
// OUTPUT: inoutPair: 19 ["deinit 9"]
run("inoutPair") { inoutPair(9) }
// OUTPUT: generic: s ["deinit GenericBox s"]
run("generic") { generic("s") }
// OUTPUT: generic: 8 ["deinit GenericBox 8"]
run("generic") { generic(8) }
// OUTPUT: weakSelfInit: 4 ["deinit WeakSelf 4 true"]
run("weakSelfInit") { weakSelfInit(4) }
// OUTPUT: tooBigFor: 12 ["deinit Big 6"]
run("tooBigFor") { tooBigFor(6) }
// OUTPUT: manyObjects: 67 ["deinit 10", "deinit 11", "deinit 12", "deinit 8", "deinit 9", "deinit Big 17"]
run("manyObjects") { manyObjects(7) }
// OUTPUT: arrayLiteral: 9 []
run("arrayLiteral") { arrayLiteral(2, 7) }
// OUTPUT: arrayOfClass: 20 ["deinit 10", "deinit 20", "deinit 30"]
run("arrayOfClass") { arrayOfClass(1) }
// OUTPUT: arrayOfString: b1 []
run("arrayOfString") { arrayOfString(1) }
// OUTPUT: arrayMutate: 107 []
run("arrayMutate") { arrayMutate(2) }
// OUTPUT: arrayLoop: 19 []
run("arrayLoop") { arrayLoop(5) }
// OUTPUT: done
print("done")
// RUN: %target-swift-frontend -enable-sil-opaque-values -O -module-name main -emit-sil %s > /dev/null
// RUN: %target-swift-frontend -enable-sil-opaque-values -O -module-name main -emit-ir %s > /dev/null
