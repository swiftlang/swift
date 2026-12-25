// RUN: %target-typecheck-verify-swift -target %target-swift-6.2-abi-triple -enable-experimental-feature OnewayCalls

// REQUIRES: concurrency
// REQUIRES: swift_feature_OnewayCalls

// All the ways in which 'nowait' cannot be used, with a few valid uses next to
// them for contrast.
//
// 'nowait' is fire-and-forget: it enqueues a call on the callee's actor without
// waiting for it, so there is nobody to receive a result or an error. It can
// be applied to a call of an actor isolated function which returns Void and
// does not throw. A '@discardableResult' function which returns a value
// cannot be sent to

struct MyError: Error {}

actor Worker {
  func process(_ item: Int) async {}
  func finish() {}
  nonisolated func log(_ line: String) {}
  func count() -> Int { 0 }
  func boom() throws {}
  func typedBoom() throws(MyError) {}
  func neverThrows() throws(Never) {}
  func ensureRunning() {}
  var name: String { "worker" }
  func update(_ value: inout Int) {}
  func updateAsync(_ value: inout Int) async {}
  func updateSecond(_ item: Int, _ value: inout Int) {}
  @discardableResult func confirm() -> Bool { true }
  @discardableResult func confirmAsync() async -> Bool { true }
  @discardableResult func confirmNeverThrows() throws(Never) -> Int { 0 }
  @discardableResult func confirmThrows() throws -> Bool { true }
  func maybeFinish() -> Void? { nil }
  func maybeFinishAsync() async -> Void? { nil }
  func identity<T>(_ value: T) -> T { value }
  func identityAsync<T>(_ value: T) async -> T { value }
  func check<E: Error>(_ error: E.Type) throws(E) {}
  func inspect<T: ~Escapable>(_ value: borrowing T) {}
  func add(_ values: Span<Int>) {}
  func addAsync(_ values: Span<Int>) async {}
  func addRaw(_ item: Int, _ bytes: RawSpan) {}
  func take(_ value: Int) {}
  func forward<each T>(_ values: repeat each T) async {}
}

class Box {
  func update() {}
}

func freeFunction() {}
@MainActor func mainActorFunction() {}
@MainActor func throwingFreeFunction() throws {}
@MainActor func rethrowingFunction(_ body: () throws -> Void) rethrows {}
@MainActor func runEscaping(_ body: @escaping @Sendable () -> Void) {}
@MainActor func runNonEscaping(_ body: () -> Void) {}
func isolatedParameter(_ worker: isolated Worker) {}

func test(_ worker: Worker, _ box: Box, _ item: Int, _ maybe: Worker?) async {
  // An async Void method
  nowait worker.process(item)

  // A synchronous Void actor method
  nowait worker.finish()

  // A global actor isolated function
  nowait mainActorFunction()

  // A function isolated through an 'isolated' parameter
  nowait isolatedParameter(worker)

  // Only calls of actor isolated functions can be sent: not a nonisolated
  // method, a method of a nonisolated class, a nonisolated free function, nor
  // a closure value
  // expected-error@+1{{'nowait' can only be applied to calls of actor isolated methods}}
  nowait worker.log("line")
  // expected-error@+1{{'nowait' can only be applied to calls of actor isolated methods}}
  nowait box.update()
  // expected-error@+1{{'nowait' can only be applied to calls of actor isolated methods}}
  nowait freeFunction()
  let closureValue: () async -> Void = {}
  // expected-error@+1{{'nowait' can only be applied to calls of actor isolated methods}}
  nowait closureValue()

  // A 'throws(Never)' method does not throw
  nowait worker.neverThrows()

  // Calls with closure arguments
  nowait runEscaping { print("escaping") }
  nowait runNonEscaping { print("non-escaping") }

  // A method which returns a value which is not discardable
  // expected-error@+1{{'nowait' cannot discard the result of a call to 'count()'}}{{3-9=await}}
  nowait worker.count()

  // A closure value which returns a value
  let counter: () -> Int = { 0 }
  // expected-error@+1{{'nowait' can only be applied to calls of actor isolated methods}}
  nowait counter()

  // A '@discardableResult' method must return 'Void' too
  // expected-error@+1{{'nowait' cannot discard the result of a call to 'confirm()'}}{{3-9=await}}
  nowait worker.confirm()
  // expected-error@+1{{'nowait' cannot discard the result of a call to 'confirmAsync()'}}{{3-9=await}}
  nowait worker.confirmAsync()
  // expected-error@+1{{'nowait' cannot discard the result of a call to 'confirmNeverThrows()'}}{{3-9=await}}
  nowait worker.confirmNeverThrows()
  // expected-error@+1{{'nowait' cannot discard the result of a call to 'confirm()'}}{{3-9=await}}
  nowait maybe?.confirm()

  // A method which returns 'Optional<Void>' returns a value, even though an
  // optional chain around a 'Void' method ('nowait maybe?.finish()') has that
  // type too
  // expected-error@+1:3{{'nowait' cannot discard the result of a call to 'maybeFinish()'}}{{3-9=await}}
  nowait worker.maybeFinish()
  // expected-error@+1:3{{'nowait' cannot discard the result of a call to 'maybeFinishAsync()'}}{{3-9=await}}
  nowait worker.maybeFinishAsync()
  // expected-error@+1:3{{'nowait' cannot discard the result of a call to 'maybeFinish()'}}{{3-9=await}}
  nowait maybe?.maybeFinish()
  // expected-error@+1:3{{'nowait' cannot discard the result of a call to 'maybeFinishAsync()'}}{{3-9=await}}
  nowait maybe?.maybeFinishAsync()
  nowait maybe?.finish()

  // A generic method is checked with the types of the call: it returns 'Void'
  // for 'T == Void' and does not throw for 'E == Never'
  nowait worker.identity(())
  nowait worker.identityAsync(())
  nowait worker.check(Never.self)
  // expected-error@+1:3{{'nowait' cannot discard the result of a call to 'identity'}}{{3-9=await}}
  nowait worker.identity(1)
  // expected-error@+1:3{{'nowait' cannot discard the result of a call to 'identityAsync'}}{{3-9=await}}
  nowait worker.identityAsync(Optional<Void>.none)
  // expected-error@+1:3{{'nowait' cannot discard error thrown by call to 'check'}}{{3-9=await}}
  nowait worker.check(MyError.self)

  // A throwing method with a result: the result is diagnosed first
  // expected-error@+1{{'nowait' cannot discard the result of a call to 'confirmThrows()'}}{{3-9=await}}
  nowait worker.confirmThrows()

  // A single-expression closure can consist of a 'nowait' call
  let closure: () -> Void = { nowait worker.finish() }
  _ = closure

  // A throwing method, diagnosed once: the operation closure of the 'nowait'
  // throws, even though the enclosing function does not
  // expected-error@+1{{'nowait' cannot discard error thrown by call to 'boom()'}}{{3-9=await}}
  nowait worker.boom()

  // A method with a typed 'throws'
  // expected-error@+1{{'nowait' cannot discard error thrown by call to 'typedBoom()'}}
  nowait worker.typedBoom()

  // A throwing free function
  // expected-error@+1{{'nowait' cannot discard error thrown by call to 'throwingFreeFunction()'}}
  nowait throwingFreeFunction()

  // A throwing closure value
  let throwingClosure: () throws -> Void = {}
  // expected-error@+1{{'nowait' can only be applied to calls of actor isolated methods}}
  nowait throwingClosure()

  // A 'rethrows' function can throw, even if its argument does not
  // expected-error@+1{{'nowait' cannot discard error thrown by call to 'rethrowingFunction'}}
  nowait rethrowingFunction({})

  // An optional chain around a call of an async method: it does not make
  // the call if 'maybe' is nil
  nowait maybe?.process(item)

  // An optional chain around a call of a synchronous method
  nowait maybe?.ensureRunning()

  // The caller does not wait for the call, so it cannot get the value of an
  // 'inout' argument back
  var value = 0
  // expected-error@+1{{'nowait' cannot be applied to a call with 'inout' arguments}}
  nowait worker.update(&value)
  // expected-error@+1{{'nowait' cannot be applied to a call with 'inout' arguments}}
  nowait worker.updateAsync(&value)
  // expected-error@+1{{'nowait' cannot be applied to a call with 'inout' arguments}}
  nowait worker.updateSecond(item, &value)
  await worker.update(&value)

  // The lifetime of a non-escapable value is bound to the caller's scope,
  // which a 'nowait' call outlives
  let numbers = [1, 2, 3]
  // expected-error@+1{{'nowait' cannot be applied to a call with non-escapable argument of type 'Span<Int>'}}
  nowait worker.add(numbers.span)
  // expected-error@+1{{'nowait' cannot be applied to a call with non-escapable argument of type 'Span<Int>'}}
  nowait worker.addAsync(numbers.span)
  // expected-error@+1{{'nowait' cannot be applied to a call with non-escapable argument of type 'RawSpan'}}
  nowait worker.addRaw(item, numbers.span.bytes)
  await worker.add(numbers.span)
  // A generic parameter which may be non-escapable is checked with the type of
  // the argument
  nowait worker.inspect(item)
  // expected-error@+1:3{{'nowait' cannot be applied to a call with non-escapable argument of type 'Span<Int>'}}
  nowait worker.inspect(numbers.span)

  // Not a function call
  // expected-error@+1{{'nowait' can only be applied to a function call}}
  nowait worker.ensureRunning
  // expected-error@+1{{'nowait' cannot be applied to computed property access}}
  nowait worker.name
}

// 'nowait' does not need an async context
func syncContext(_ worker: Worker) {
  nowait worker.ensureRunning()
  nowait worker.finish()
  nowait mainActorFunction()
}

// A 'nowait' call is of type 'Void', so it can be the body of a
// single-expression function, or returned from a 'Void' function
func singleExpression(_ worker: Worker) { nowait worker.finish() }
func explicitReturn(_ worker: Worker) {
  return nowait worker.finish()
}

// Only actor isolated functions can be sent to
actor IsolationWorker {
  func isolated() {}
  nonisolated func describe() {}
  nonisolated(nonsending) func log(_ s: String) async {}
  @concurrent func compute() async {}
}

@MainActor struct MainActorBox {
  func update() {}
}

func isolation(_ worker: IsolationWorker, _ box: MainActorBox) async {
  nowait worker.isolated()
  nowait box.update()
  // expected-error@+1{{'nowait' can only be applied to calls of actor isolated methods}}
  nowait worker.describe()
  // expected-error@+1{{'nowait' can only be applied to calls of actor isolated methods}}
  nowait worker.log("hello")
  // expected-error@+1{{'nowait' can only be applied to calls of actor isolated methods}}
  nowait worker.compute()
  // A function value may be sent if its function type is actor isolated
  let isolatedClosure: @MainActor () -> Void = {}
  nowait isolatedClosure()
  let closure: () -> Void = {}
  // expected-error@+1{{'nowait' can only be applied to calls of actor isolated methods}}
  nowait closure()
}

// ==== -----------------------------------------------------------------------
// MARK: 'nowait' combined with 'await'

// 'nowait' does not wait for the call, so it cannot be combined with 'await',
// in either order. An 'await' within the arguments of a 'nowait' call is fine,
// it is evaluated by the caller before the call is sent

func value() async -> Int { 0 }

// ==== -----------------------------------------------------------------------
// MARK: 'await nowait'

func awaitNowait(_ worker: Worker) async throws {
  // expected-error@+1:3{{'await' cannot be combined with 'nowait'; an operation cannot be both awaited on and sent without waiting for its result}}{{3-9=}}
  await nowait worker.finish()

  // expected-error@+2:7{{'await' cannot be combined with 'nowait'}}{{7-13=}}
  // expected-warning@+1:3{{no calls to throwing functions occur within 'try' expression}}
  try await nowait worker.finish()

  // expected-error@+1:3{{'await' cannot be combined with 'nowait'}}{{3-9=}}
  await (nowait worker.finish())

  // expected-warning@+3:3{{'try' must precede 'await'}}
  // expected-error@+2:3{{'await' cannot be combined with 'nowait'}}{{3-9=}}
  // expected-warning@+1:9{{no calls to throwing functions occur within 'try' expression}}
  await try nowait worker.finish()

  // Also when the 'nowait' is used as a value
  // expected-error@+1:11{{'await' cannot be combined with 'nowait'}}{{11-17=}}
  let _ = await nowait worker.finish()

  // Only the 'await' next to the 'nowait' is diagnosed, the outer one then has
  // nothing to await
  // expected-error@+2:9{{'await' cannot be combined with 'nowait'}}{{9-15=}}
  // expected-warning@+1:3{{no 'async' operations occur within 'await' expression}}
  await await nowait worker.finish()
}

// ==== -----------------------------------------------------------------------
// MARK: 'nowait await'

func nowaitAwait(_ worker: Worker) async {
  // expected-error@+1:10{{'nowait' cannot be combined with 'await'; an operation cannot be both awaited on and sent without waiting for its result}}{{10-16=}}
  nowait await worker.finish()

  // expected-error@+1:10{{'nowait' cannot be combined with 'await'}}{{10-16=}}
  nowait await worker.take(1)

  // expected-error@+1:10{{'nowait' cannot be combined with 'await'}}{{10-16=}}
  nowait await await worker.finish()
}

// ==== -----------------------------------------------------------------------
// MARK: Valid

func valid(_ worker: Worker) async throws {
  // An 'await' in an argument is evaluated by the caller
  nowait worker.take(await value())

  nowait worker.finish()
}

// ==== -----------------------------------------------------------------------
// MARK: Property and subscript access

// 'nowait' cannot be applied to a property or subscript access, nor to the
// assignment of a property. The diagnostic tells stored and computed
// properties apart

actor PropertyWorker {
  var count: Int = 0

  var message: String {
    get async { "" }
  }

  var name: String {
    get { "" }
    set {}
  }

  subscript(index: Int) -> String {
    get { "" }
    set {}
  }

  static var shared: Int { 0 }
}

func propertyAccess(worker: PropertyWorker, maybe: PropertyWorker?) async {
  nowait worker.count // expected-error@:3{{'nowait' cannot be applied to property access}}
  nowait worker.message // expected-error@:3{{'nowait' cannot be applied to computed property access}}
  nowait worker.name // expected-error@:3{{'nowait' cannot be applied to computed property access}}
  nowait maybe?.count // expected-error@:3{{'nowait' cannot be applied to property access}}
  nowait maybe?.name // expected-error@:3{{'nowait' cannot be applied to computed property access}}
  nowait PropertyWorker.shared // expected-error@:3{{'nowait' cannot be applied to computed property access}}
  nowait worker.count = 1 // expected-error@:3{{'nowait' cannot be applied to property assignment}}
  nowait worker.name = "Caplin" // expected-error@:3{{'nowait' cannot be applied to computed property assignment}}
  nowait maybe?.name = "Caplin" // expected-error@:3{{'nowait' cannot be applied to computed property assignment}}
  nowait worker[0] // expected-error{{'nowait' cannot be applied to subscript access}}
  nowait worker[0] = "x" // expected-error{{'nowait' cannot be applied to subscript access}}
}

func propertyAccessSync(worker: PropertyWorker) {
  nowait worker.count // expected-error@:3{{'nowait' cannot be applied to property access}}
  nowait worker.count = 1 // expected-error@:3{{'nowait' cannot be applied to property assignment}}
  nowait worker.name = "Caplin" // expected-error@:3{{'nowait' cannot be applied to computed property assignment}}
  nowait worker[0] // expected-error{{'nowait' cannot be applied to subscript access}}
}

// ==== -----------------------------------------------------------------------
// MARK: Evaluation at the call site

// 'nowait' evaluates the receiver, the callee and the arguments of a call which
// runs in a new task at the call site, also in an optional chain. Their
// effects therefore happen at the call site and need their own 'try' or
// 'await' there. A call which cannot be evaluated this way is diagnosed,
// rather than evaluated in the task

func mayThrow() throws -> Int { 0 }
func asyncValue() async -> Int { 0 }

@MainActor struct Counter {
  var count = 0
  mutating func increment() async { count += 1 }
  mutating func incrementSync() { count += 1 }
}

func optionalChainArgumentThrows(_ maybe: Worker?) {
  // expected-error@+1{{call can throw, but it is not marked with 'try' and the error is not handled}}
  nowait maybe?.process(mayThrow())
}

func optionalChainArgumentThrowsInThrowingContext(_ maybe: Worker?) throws {
  nowait maybe?.process(try mayThrow())
}

func optionalChainArgumentAwaits(_ maybe: Worker?) async {
  // expected-error@+1{{expression is 'async' but is not marked with 'await'}}
  nowait maybe?.process(asyncValue())
  // expected-note@-1{{call is 'async'}}

  nowait maybe?.process(await asyncValue())
}

func argumentThrows(_ worker: Worker) throws {
  nowait worker.process(try mayThrow())
}

func packExpansion<each T: Sendable>(_ worker: Worker, _ values: repeat each T) {
  // expected-error@+1{{'nowait' cannot be applied to a call with a pack expansion argument}}
  nowait worker.forward(repeat each values)
}

@MainActor func mutatingMethod() {
  var counter = Counter()
  // expected-error@+1{{'nowait' cannot be applied to a call of a mutating method}}
  nowait counter.increment()
  // expected-error@+1:3{{'nowait' cannot be applied to a call of a mutating method}}
  nowait counter.incrementSync()
  _ = counter
}

// ==== -----------------------------------------------------------------------
// MARK: Optional chains

// The links of an optional chain around a 'nowait' call are evaluated at the
// call site, so each of them must be accessible synchronously from the
// caller's isolation

actor Callable {
  func call(_ value: Int) {}

  var next: Callable? { nil } // expected-note{{property declared here}}
  nonisolated var nonisolatedSynchronousNext: Callable? { nil }
  nonisolated var nextAsync: Callable? {
    get async { nil }
  }
}

func optionalChainLinks(callable: Callable?) { // expected-note{{add 'async' to function 'optionalChainLinks(callable:)' to make it asynchronous}}
  nowait callable?.call(1)
  nowait callable?.nonisolatedSynchronousNext?.call(2)
  // expected-error@+1:20{{actor-isolated property 'next' can not be referenced from a nonisolated context}}
  nowait callable?.next?.call(3)
  // expected-error@+1:10{{'async' property access in a function that does not support concurrency}}
  nowait callable?.nextAsync?.call(4)
}

func optionalChainLinksAsync(callable: Callable?) async {
  nowait callable?.nonisolatedSynchronousNext?.call(5)
  // expected-error@+1:20{{actor-isolated property 'next' cannot be accessed from outside of the actor}}
  nowait callable?.next?.call(6)
  // expected-error@+1:10{{expression is 'async' but is not marked with 'await'}}
  nowait callable?.nextAsync?.call(7)
  // expected-note@-1:10{{property access is 'async'}}

  if let next = await callable?.next {
    nowait next.call(8)
  }
}

extension Callable {
  func inside() {
    // 'next' is accessed on 'self', in the same isolation
    nowait next?.call(9)
  }
}

// ==== -----------------------------------------------------------------------
// MARK: Throwing receiver

// The receiver of a 'nowait' call is evaluated at the call site as well: if it
// throws, the error propagates to the caller, and no call is enqueued

func makeWorker() throws -> Worker { Worker() }

func receiverThrows() throws {
  try nowait makeWorker().finish()
}

func receiverThrowsWithoutTry() throws {
  // expected-error@+4:10{{call can throw but is not marked with 'try'}}
  // expected-note@+3:10{{did you mean to use 'try'?}}
  // expected-note@+2:10{{did you mean to handle error as optional value?}}
  // expected-note@+1:10{{did you mean to disable error propagation?}}
  nowait makeWorker().finish()
}

func receiverThrowsNotHandled() {
  // expected-error@+1:3{{errors thrown from here are not handled}}
  try nowait makeWorker().finish()
}

// ==== -----------------------------------------------------------------------
// MARK: 'Never' returning methods

// A method which does not return, does not return 'Void' either

actor Terminator {
  func stop() -> Never { fatalError() }
  func stopAsync() async -> Never { fatalError() }
}

func neverReturning(_ terminator: Terminator) {
  // expected-error@+1:3{{'nowait' cannot discard the result of a call to 'stop()'}}{{3-9=await}}
  nowait terminator.stop()
  // expected-error@+1:3{{'nowait' cannot discard the result of a call to 'stopAsync()'}}{{3-9=await}}
  nowait terminator.stopAsync()
}

// ==== -----------------------------------------------------------------------
// MARK: Actor isolated callees

// Any function which is isolated to an actor can be sent to: a method or a
// free function isolated to a global actor, a function with an 'isolated'
// parameter, and a function value whose type is isolated to a global actor
// or has an 'isolated' parameter. A function value with a dynamic isolation
// cannot, since the actor to enqueue the call on is not known statically. An
// optional 'isolated' parameter cannot either, since its argument may be nil,
// and the call then is not isolated to any actor

@globalActor actor CustomGlobalActor {
  static let shared = CustomGlobalActor()
}

@CustomGlobalActor func customGlobalActorFunction() {}
@CustomGlobalActor func customGlobalActorFunctionAsync() async {}
@MainActor func mainActorFunctionAsync() async {}

@MainActor final class MainActorClass {
  func update() {}
  static func staticUpdate() {}
}

struct IsolatedParameterHelper {
  func run(on worker: isolated Worker) {}
  mutating func mutatingRun(on worker: isolated Worker) {}
}

func optionalIsolatedParameter(_ actor: isolated (any Actor)?) {}
func defaultIsolation(isolation: isolated (any Actor)? = #isolation) {}

func actorIsolatedCallees(_ worker: Worker, _ object: MainActorClass,
                          _ helper: IsolatedParameterHelper) async {
  nowait customGlobalActorFunction()
  nowait customGlobalActorFunctionAsync()
  nowait mainActorFunctionAsync()
  nowait object.update()
  nowait MainActorClass.staticUpdate()
  nowait helper.run(on: worker)
  // expected-error@+1:3{{'nowait' cannot be applied to a call isolated through an optional 'isolated' parameter}}
  nowait optionalIsolatedParameter(worker)
  // expected-error@+1:3{{'nowait' cannot be applied to a call isolated through an optional 'isolated' parameter}}
  nowait defaultIsolation()

  let mainActorValue: @MainActor () -> Void = {}
  nowait mainActorValue()
  let customGlobalActorValue: @CustomGlobalActor (Int) -> Void = { _ in }
  nowait customGlobalActorValue(1)
  let isolatedParameterValue: (isolated Worker) -> Void = { _ in }
  nowait isolatedParameterValue(worker)
  let optionalIsolatedParameterValue: (isolated Worker?) -> Void = { _ in }
  // expected-error@+1:3{{'nowait' cannot be applied to a call isolated through an optional 'isolated' parameter}}
  nowait optionalIsolatedParameterValue(worker)

  let isolatedAny: @isolated(any) () -> Void = {}
  // expected-error@+1:3{{'nowait' can only be applied to calls of actor isolated methods}}
  nowait isolatedAny()
  let nonsending: nonisolated(nonsending) () async -> Void = {}
  // expected-error@+1:3{{'nowait' can only be applied to calls of actor isolated methods}}
  nowait nonsending()
  let concurrent: @concurrent () async -> Void = {}
  // expected-error@+1:3{{'nowait' can only be applied to calls of actor isolated methods}}
  nowait concurrent()

  // The call cannot mutate the caller's value after the caller moved on
  var mutableHelper = helper
  // expected-error@+1:3{{'nowait' cannot be applied to a call of a mutating method}}
  nowait mutableHelper.mutatingRun(on: worker)
  _ = mutableHelper
}
