// RUN: %target-swift-frontend %s -emit-ir -O -module-name main -o /dev/null
// RUN: %target-swift-frontend %s -emit-ir -O -module-name main -num-threads 4 -o /dev/null

// REQUIRES: concurrency

// rdar://194713687
// PackTypeElimination replaces the opened pack element archetype
// `(each P).Handle` with the concrete type witness. For P = Concrete<Int> that
// witness is an opaque result type. The opaque archetype must be replaced with
// its underlying type, like the generic specializer does. Otherwise the pass
// leaves accesses to the opaque type, which SIL type lowering sees as
// loadable, and IRGen crashes on the resulting `load`.

protocol Prerequisite: Sendable {
  associatedtype Handle: Invalidatable
  func execute() async -> Handle?
}

protocol Invalidatable: Sendable {
  func invalidate()
}

struct Underlying: Invalidatable {
  let fn: @Sendable () -> Void
  func invalidate() { fn() }
}

struct Concrete<T: Sendable>: Prerequisite {
  let t: T
  func execute() -> (some Invalidatable)? {
    Underlying(fn: {})
  }
}

struct Erased: Invalidatable {
  let fn: @Sendable () -> Void
  func invalidate() { fn() }
}

struct AnyPrerequisite: Prerequisite {
  let fn: @Sendable () async -> Erased?
  func execute() async -> Erased? { await fn() }
}

struct Compound {
  let run: @Sendable () async -> @Sendable () -> Void

  init<each P: Prerequisite>(_ prerequisites: repeat each P) {
    run = {
      let handles = (repeat await (each prerequisites).execute())
      return {
        for case .some(let handle) in repeat each handles {
          handle.invalidate()
        }
      }
    }
  }
}

public func test() async {
  let c = Compound(Concrete(t: 1), AnyPrerequisite(fn: { nil }))
  await c.run()()
}
