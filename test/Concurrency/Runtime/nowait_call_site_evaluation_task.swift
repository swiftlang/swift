// RUN: %target-run-simple-swift(-parse-as-library -target %target-swift-6.2-abi-triple -enable-experimental-feature OnewayCalls) | %FileCheck %s

// REQUIRES: concurrency
// REQUIRES: executable_test
// REQUIRES: concurrency_runtime
// REQUIRES: swift_feature_OnewayCalls

// UNSUPPORTED: back_deployment_runtime

// A 'nowait' of an 'async' method runs the call in a new task. The receiver
// and the arguments are still evaluated at the call site, also in an optional
// chain, which evaluates nothing after the link that fails, also through an
// existential receiver. A function value is
// read at the call site too, so the task does not observe a later write.
// See 'nowait_evaluation_timing.swift' for the synchronous lowering

protocol Loggable: Actor {
  func log(_ value: Int) async
  func logSync(_ value: Int)
  nonisolated var next: (any Loggable)? { get }
}

protocol LoggerFactory {
  func find() -> (any Loggable)?
}

actor Logger: Loggable {
  var logged: [Int] = []
  nonisolated let next: (any Loggable)?

  init(next: (any Loggable)? = nil) {
    self.next = next
  }

  func log(_ value: Int) async {
    logged.append(value)
  }

  func logSync(_ value: Int) {
    logged.append(value)
  }

  func drain() -> [Int] { logged }
}

struct Factory: LoggerFactory {
  let logger: (any Loggable)?

  func find() -> (any Loggable)? {
    print("evaluated factory")
    return logger
  }
}

func existentialReceiver(_ logger: (any Loggable)?) -> (any Loggable)? {
  print("evaluated existential receiver")
  return logger
}

func factory(_ logger: (any Loggable)?) -> any LoggerFactory {
  print("evaluated factory receiver")
  return Factory(logger: logger)
}

func receiver(_ logger: Logger?) -> Logger? {
  print("evaluated receiver")
  return logger
}

func argument(_ value: Int) -> Int {
  print("evaluated argument \(value)")
  return value
}

@MainActor var handlerRan = false

@main struct Main {
  static func main() async {
    let logger = Logger()

    // A non-nil optional chain evaluates the receiver and the arguments
    // before the next statement
    print("before nowait")
    nowait receiver(logger)?.log(argument(1))
    print("after nowait")
    // CHECK: before nowait
    // CHECK-NEXT: evaluated receiver
    // CHECK-NEXT: evaluated argument 1
    // CHECK-NEXT: after nowait

    // A nil optional chain evaluates the receiver only
    print("before nil nowait")
    nowait receiver(nil)?.log(argument(2))
    print("after nil nowait")
    // CHECK-NEXT: before nil nowait
    // CHECK-NEXT: evaluated receiver
    // CHECK-NEXT: after nil nowait

    // A function value is read at the call site
    var handler: @MainActor (Int) -> Void = { value in
      print("first handler \(value)")
      handlerRan = true
    }
    nowait handler(argument(3))
    handler = { value in print("second handler \(value)") }
    _ = handler
    // CHECK-NEXT: evaluated argument 3

    // An optional existential receiver, with an 'async' and a synchronous
    // method
    nowait existentialReceiver(logger)?.log(argument(4))
    nowait existentialReceiver(logger)?.logSync(argument(5))
    nowait existentialReceiver(nil)?.log(argument(-1))
    // CHECK-NEXT: evaluated existential receiver
    // CHECK-NEXT: evaluated argument 4
    // CHECK-NEXT: evaluated existential receiver
    // CHECK-NEXT: evaluated argument 5
    // CHECK-NEXT: evaluated existential receiver

    // An optional actor returned by a method of an existential receiver
    nowait factory(logger).find()?.log(argument(6))
    nowait factory(nil).find()?.log(argument(-2))
    // CHECK-NEXT: evaluated factory receiver
    // CHECK-NEXT: evaluated factory
    // CHECK-NEXT: evaluated argument 6
    // CHECK-NEXT: evaluated factory receiver
    // CHECK-NEXT: evaluated factory

    // A chain with two optional existentials, which fails at the second one
    // or not
    let chained = Logger(next: logger)
    nowait existentialReceiver(chained)?.next?.log(argument(7))
    nowait existentialReceiver(logger)?.next?.log(argument(-3))
    // CHECK-NEXT: evaluated existential receiver
    // CHECK-NEXT: evaluated argument 7
    // CHECK-NEXT: evaluated existential receiver

    var logged = await logger.drain()
    var attempts = 0
    while logged.count < 5 && attempts < 10_000 {
      await Task.yield()
      logged = await logger.drain()
      attempts += 1
    }
    print("logged \(logged.sorted())")

    // The handler is enqueued on the main actor, which this function is
    // isolated to, so it only runs once this function yields the main actor
    attempts = 0
    while !handlerRan && attempts < 10_000 {
      await Task.yield()
      attempts += 1
    }
    // CHECK-DAG: first handler 3
    // CHECK-DAG: logged [1, 4, 5, 6, 7]
  }
}
