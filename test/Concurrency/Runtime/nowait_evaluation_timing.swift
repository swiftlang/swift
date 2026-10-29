// RUN: %target-run-simple-swift(-parse-as-library -target %target-swift-6.2-abi-triple -enable-experimental-feature OnewayCalls) | %FileCheck %s

// REQUIRES: concurrency
// REQUIRES: executable_test
// REQUIRES: concurrency_runtime
// REQUIRES: swift_feature_OnewayCalls

// UNSUPPORTED: back_deployment_runtime

// 'nowait' evaluates the receiver and the arguments at the call site, in
// program order, and sends the resulting values to the new task, rather than
// evaluating them later in the task

// The caller runs on the main actor, and the operation closure inherits that
// isolation, so it cannot run before the caller suspends. That would keep a
// later evaluation in the task deterministic, rather than flaky

actor Logger {
  var logged: [Int] = []

  func log(_ value: Int) {
    logged.append(value)
  }

  func logLazily(_ value: @autoclosure () -> Int) {
    logged.append(value())
  }

  func drain() -> [Int] { logged }
}

func receiver(_ logger: Logger) -> Logger {
  print("evaluated receiver")
  return logger
}

func argument(_ value: Int) -> Int {
  print("evaluated argument \(value)")
  return value
}

struct Failure: Error {}

func throwingReceiver(_ logger: Logger) throws -> Logger {
  throw Failure()
}

func throwingArgument() throws -> Int {
  throw Failure()
}

// Magic literals and '#isolation' in the arguments of a 'nowait', explicit or as
// caller-side default arguments, have the same values as in an 'await' of the
// same call: they are evaluated in the caller, not in the closure which the
// 'nowait' is lowered to. Each 'await' and 'nowait' pair is on one line, so that
// '#line' is the same too
actor Recorder {
  var values: [String: String] = [:]

  func explicit(_ label: String, _ line: Int, _ function: String,
                _ fileID: String) {
    values[label] = "line=\(line) function=\(function) fileID=\(fileID)"
  }

  func defaults(_ label: String, line: Int = #line,
                function: String = #function, fileID: String = #fileID) {
    values[label] = "line=\(line) function=\(function) fileID=\(fileID)"
  }

  func isolation(_ label: String, _ isolation: (any Actor)?) {
    values[label] = describe(isolation)
  }

  func isolationDefault(_ label: String,
                        isolation: (any Actor)? = #isolation) {
    values[label] = describe(isolation)
  }

  // An async callee is lowered to a task rather than enqueued directly
  func asyncIsolation(_ label: String, _ isolation: (any Actor)?) async {
    values[label] = describe(isolation)
  }

  func asyncIsolationDefault(_ label: String,
                             isolation: (any Actor)? = #isolation) async {
    values[label] = describe(isolation)
  }

  func store(_ label: String, _ value: String) { values[label] = value }

  func drain() -> [String: String] { values }
}

// A function isolated to its 'isolated' parameter, which is passed the
// caller's actor, runs on the caller's actor for a 'nowait' as well
func onCallerIsolation(_ r: Recorder, _ label: String,
                       isolation: isolated any Actor) async {
  await r.store(label, describe(isolation))
}

actor Caller {
  func run(_ r: Recorder) async {
    await r.explicit("await", #line, #function, #fileID); nowait r.explicit("nowait", #line, #function, #fileID)
    await r.defaults("await defaults"); nowait r.defaults("nowait defaults")
    await r.isolation("await isolation", #isolation); nowait r.isolation("nowait isolation", #isolation)
    await r.isolationDefault("await isolationDefault"); nowait r.isolationDefault("nowait isolationDefault")
    await r.asyncIsolation("await asyncIsolation", #isolation); nowait r.asyncIsolation("nowait asyncIsolation", #isolation)
    await r.asyncIsolationDefault("await asyncIsolationDefault"); nowait r.asyncIsolationDefault("nowait asyncIsolationDefault")
    await onCallerIsolation(r, "await isolatedParameter", isolation: self); nowait onCallerIsolation(r, "nowait isolatedParameter", isolation: self)

    var values = await r.drain()
    var attempts = 0
    while values.count < 14 && attempts < 10_000 {
      await Task.yield()
      values = await r.drain()
      attempts += 1
    }
    for kind in ["", " defaults", " isolation", " isolationDefault",
                 " asyncIsolation", " asyncIsolationDefault",
                 " isolatedParameter"] {
      let awaited = values["await" + kind] ?? "missing"
      let sent = values["nowait" + kind] ?? "missing"
      print("nowait\(kind): \(sent), same as await: \(sent == awaited)")
    }
  }
}

func describe(_ isolation: (any Actor)?) -> String {
  switch isolation {
  case nil: return "nil"
  case is Caller: return "Caller"
  case is Recorder: return "Recorder"
  case .some: return "other"
  }
}

@main struct Main {
  static func main() async {
    let logger = Logger()

    // The receiver and the arguments are evaluated before the next statement
    print("before nowait")
    nowait receiver(logger).log(argument(1))
    print("after nowait")
    // CHECK: before nowait
    // CHECK-NEXT: evaluated receiver
    // CHECK-NEXT: evaluated argument 1
    // CHECK-NEXT: after nowait

    // A captured variable is read at the call site, so the call does not
    // observe a later write
    var counter = 10
    nowait logger.log(counter)
    counter += 1

    var logged = await logger.drain()
    var attempts = 0
    while logged.count < 2 && attempts < 10_000 {
      await Task.yield()
      logged = await logger.drain()
      attempts += 1
    }
    print("logged \(logged.sorted()), counter \(counter)")
    // CHECK: logged [1, 10], counter 11

    // A receiver or an argument which throws propagates the error to the
    // caller, and no call is enqueued. In an optional chain, nothing after a
    // 'nil' link is evaluated
    let thrower = Logger()
    do {
      try nowait throwingReceiver(thrower).log(argument(2))
    } catch {
      print("receiver threw \(error)")
    }
    do {
      nowait thrower.log(try throwingArgument())
    } catch {
      print("argument threw \(error)")
    }
    let missing: Logger? = nil
    nowait missing?.log(argument(3))
    nowait thrower.log(4)
    print("thrower logged \(await thrower.drain())")
    // CHECK: receiver threw Failure()
    // CHECK-NEXT: argument threw Failure()
    // CHECK-NEXT: thrower logged [4]

    // An '@autoclosure' argument is evaluated by the callee, so when the call
    // runs on the actor, after the caller moved on
    let lazy = Logger()
    print("before autoclosure nowait")
    nowait lazy.logLazily(argument(20))
    print("after autoclosure nowait")
    print("lazy logged \(await lazy.drain())")
    // CHECK-NEXT: before autoclosure nowait
    // CHECK-NEXT: after autoclosure nowait
    // CHECK-NEXT: evaluated argument 20
    // CHECK-NEXT: lazy logged [20]

    await Caller().run(Recorder())
    // CHECK: nowait: line={{[0-9]+}} function=run(_:) fileID=main/nowait_evaluation_timing.swift, same as await: true
    // CHECK-NEXT: nowait defaults: line={{[0-9]+}} function=run(_:) fileID=main/nowait_evaluation_timing.swift, same as await: true
    // CHECK-NEXT: nowait isolation: Caller, same as await: true
    // CHECK-NEXT: nowait isolationDefault: Caller, same as await: true
    // CHECK-NEXT: nowait asyncIsolation: Caller, same as await: true
    // CHECK-NEXT: nowait asyncIsolationDefault: Caller, same as await: true
    // CHECK-NEXT: nowait isolatedParameter: Caller, same as await: true
  }
}
