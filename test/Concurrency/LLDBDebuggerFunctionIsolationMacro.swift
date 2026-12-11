// RUN: %target-swift-frontend -target %target-swift-6.0-abi-triple -debugger-support %s -typecheck -verify -verify-additional-prefix concurrent-
// RUN: %target-swift-frontend -target %target-swift-6.0-abi-triple -debugger-support %s -typecheck -verify -verify-additional-prefix concurrent- -strict-concurrency=complete
// RUN: %target-swift-frontend -target %target-swift-6.0-abi-triple -debugger-support %s -typecheck -verify -enable-upcoming-feature NonisolatedNonsendingByDefault -D NONSENDING_BY_DEFAULT
// RUN: %target-swift-frontend -target %target-swift-6.0-abi-triple -debugger-support %s -emit-silgen -D NO_ERRORS -o /dev/null
// RUN: %target-swift-frontend -target %target-swift-6.0-abi-triple -debugger-support %s -emit-silgen -D NO_ERRORS -enable-upcoming-feature NonisolatedNonsendingByDefault -D NONSENDING_BY_DEFAULT -o /dev/null

// REQUIRES: concurrency
// REQUIRES: swift_feature_NonisolatedNonsendingByDefault

// checkFunctionActorIsolation skips ActorIsolationChecker for
// @LLDBDebuggerFunction bodies, so #isolation in them stays unresolved unless
// another check resolves it. Outside of nonisolated(nonsending) functions,
// SILGen cannot emit an unresolved #isolation, so it is diagnosed. The 6.0
// triple makes next(isolation:) available, so the `for await` cases check that
// debugger expressions pass nil to it.

func takesIsolation(_ isolation: isolated (any Actor)? = #isolation) {}

enum MyError: Error {}

// MARK: Cases that compile through SILGen.

func not_a_debugger_function() -> (any Actor)? {
  return #isolation
}

@LLDBDebuggerFunction
func lldb_expr_local_types() {
  // Members of local types are checked separately.
  actor LocalActor {
    func f() -> (any Actor)? { #isolation }
  }
  struct LocalStruct {
    func f() -> (any Actor)? { #isolation }
  }
  _ = LocalActor()
  _ = LocalStruct()
}

@LLDBDebuggerFunction
func lldb_expr_local_function_defaults() {
  // DefaultInitializerIsolation resolves a callee-side default argument.
  func calleeSide(_ actors: [(any Actor)?] = [#isolation]) {}
  calleeSide()
  // A caller-side default argument is only emitted at call sites.
  func uncalled(_ isolation: isolated (any Actor)? = #isolation) {}
}

@LLDBDebuggerFunction
func lldb_expr_nonisolated_nonsending() {
  // SILGen emits #isolation of type `(any Actor)?` from the implicit isolated
  // parameter.
  nonisolated(nonsending) func local() async -> (any Actor)? {
    takesIsolation()
    // Closures before #isolation do not change its enclosing function.
    Task {}
    _ = { 1 }()
    return #isolation
  }
  Task { _ = await local() }
}

#if NONSENDING_BY_DEFAULT
@LLDBDebuggerFunction
func lldb_expr_nonsending_by_default() {
  // A plain async local function is nonisolated(nonsending).
  func local() async -> (any Actor)? { #isolation }
  Task { _ = await local() }
}
#endif

@LLDBDebuggerFunction
func lldb_expr_for_await() {
  // `for await` passes nil to next(isolation:), which keeps typed throws.
  func iterate<S: AsyncSequence>(_ s: S) async where S.Failure == Never {
    for await _ in s {}
  }
  func iterateExistential(_ s: any AsyncSequence<Int, Never>) async {
    for await _ in s {}
  }
  func iterateTypedThrows(_ s: some AsyncSequence<Int, MyError>) async throws(MyError) {
    for try await _ in s {}
  }
  nonisolated(nonsending) func iterateNonsending(_ s: some AsyncSequence<Int, Never>) async {
    for await _ in s {}
  }
  Task {
    let stream = AsyncStream<Int>(unfolding: { nil })
    for await _ in stream {}
    await iterate(stream)
    await iterateExistential(stream)
    await iterateNonsending(stream)
  }
}

#if !NO_ERRORS

// MARK: Cases that are diagnosed.

@LLDBDebuggerFunction
func lldb_expr_direct() -> (any Actor)? {
  return #isolation // expected-error@:10{{'#isolation' is not yet supported in debugger expressions}}
}

@LLDBDebuggerFunction
func lldb_expr_default_argument() {
  takesIsolation() // expected-error@:17{{'#isolation' (introduced by a default argument) is not yet supported in debugger expressions}}
}

@LLDBDebuggerFunction
func lldb_expr_default_argument_from_other_module() {
  Task {
    await withTaskGroup(of: Int.self) { _ in } // expected-error@:24{{'#isolation' (introduced by a default argument) is not yet supported in debugger expressions}}
  }
}

func takesAutoclosure(_ value: @autoclosure () -> (any Actor)? = #isolation) {}

@LLDBDebuggerFunction
func lldb_expr_autoclosure_default_argument() {
  takesAutoclosure() // expected-error@:19{{'#isolation' (introduced by a default argument) is not yet supported in debugger expressions}}
}

@propertyWrapper struct Wrapper {
  var wrappedValue: Int
  init(wrappedValue: Int, isolation: isolated (any Actor)? = #isolation) {
    self.wrappedValue = wrappedValue
  }
}

@LLDBDebuggerFunction
func lldb_expr_property_wrapper_default_argument() {
  @Wrapper var x = 1 // expected-error@:4{{'#isolation' (introduced by a default argument) is not yet supported in debugger expressions}}
  _ = x
}

@LLDBDebuggerFunction
func lldb_expr_closure() {
  Task {
    _ = #isolation as (any Actor)? // expected-error@:9{{'#isolation' is not yet supported in debugger expressions}}
  }
}

@LLDBDebuggerFunction
func lldb_expr_for_await_body(_ stream: AsyncStream<Int>) {
  Task {
    for await _ in stream {
      _ = #isolation as (any Actor)? // expected-error@:11{{'#isolation' is not yet supported in debugger expressions}}
    }
  }
}

@LLDBDebuggerFunction
func lldb_expr_for_await_in_sync_function(_ stream: AsyncStream<Int>) { // expected-note@:6{{add 'async' to function 'lldb_expr_for_await_in_sync_function' to make it asynchronous}}
  for await _ in stream {} // expected-error@:3{{'async' in a function that does not support concurrency}}
}

@LLDBDebuggerFunction
func lldb_expr_local_function() -> (any Actor)? {
  func local() -> (any Actor)? {
    #isolation // expected-error@:5{{'#isolation' is not yet supported in debugger expressions}}
  }
  return local()
}

@LLDBDebuggerFunction
func lldb_expr_closure_in_nonisolated_nonsending() {
  nonisolated(nonsending) func local() async {
    Task {
      _ = #isolation as (any Actor)? // expected-error@:11{{'#isolation' is not yet supported in debugger expressions}}
    }
  }
}

@LLDBDebuggerFunction
func lldb_expr_lazy_var() {
  lazy var x: (any Actor)? = #isolation // expected-error@:30{{'#isolation' is not yet supported in debugger expressions}}
  _ = x
}

@LLDBDebuggerFunction
func lldb_expr_pattern(_ x: Int?) {
  if case #isolation = x {} // expected-error@:11{{'#isolation' is not yet supported in debugger expressions}}
}

actor A {}

extension A {
  @LLDBDebuggerFunction
  final func lldb_expr_actor() -> A {
    let a: A = #isolation // expected-error@:16{{'#isolation' is not yet supported in debugger expressions}}
    return a
  }
}

@MainActor class C {}

extension C {
  @LLDBDebuggerFunction
  final func lldb_expr_main_actor() -> (any Actor)? {
    #isolation // expected-error@:5{{'#isolation' is not yet supported in debugger expressions}}
  }
}

@LLDBDebuggerFunction
func lldb_expr_nonisolated_nonsending_other_type() {
  // SILGen emits #isolation only as a value of type `(any Actor)?`.
  nonisolated(nonsending) func local() async {
    print(#isolation) // expected-error@:11{{'#isolation' is not yet supported in debugger expressions}}
  }
}

@LLDBDebuggerFunction
func lldb_expr_nonisolated_nonsending_lazy_var() {
  // SILGen emits the initializer in the synchronous getter.
  nonisolated(nonsending) func local() async -> (any Actor)? {
    lazy var x: (any Actor)? = #isolation // expected-error@:32{{'#isolation' is not yet supported in debugger expressions}}
    return x
  }
}

@LLDBDebuggerFunction
func lldb_expr_after_nonisolated_nonsending() -> (any Actor)? {
  nonisolated(nonsending) func local() async {}
  return #isolation // expected-error@:10{{'#isolation' is not yet supported in debugger expressions}}
}

@LLDBDebuggerFunction
func lldb_expr_async_local_function() {
  // Without NonisolatedNonsendingByDefault, the local function is concurrent.
  func local() async -> (any Actor)? {
    #isolation // expected-concurrent-error@:5{{'#isolation' is not yet supported in debugger expressions}}
  }
  Task { _ = await local() }
}

@LLDBDebuggerFunction
func lldb_expr_string_interpolation() {
  _ = "\(#isolation as (any Actor)?)" // expected-error@:10{{'#isolation' is not yet supported in debugger expressions}}
}

@LLDBDebuggerFunction
func lldb_expr_defer() {
  defer {
    _ = #isolation as (any Actor)? // expected-error@:9{{'#isolation' is not yet supported in debugger expressions}}
  }
  _ = 0
}

@LLDBDebuggerFunction
func lldb_expr_local_accessors() {
  var computed: (any Actor)? {
    #isolation // expected-error@:5{{'#isolation' is not yet supported in debugger expressions}}
  }
  var observed = 0 {
    didSet {
      _ = #isolation as (any Actor)? // expected-error@:11{{'#isolation' is not yet supported in debugger expressions}}
    }
  }
  _ = computed
  observed = 1
  _ = observed
}

struct WithSubscript {
  subscript(i: Int, isolation: isolated (any Actor)? = #isolation) -> Int { i }
}

enum WithCase {
  case c(isolation: (any Actor)? = #isolation)
}

@LLDBDebuggerFunction
func lldb_expr_subscript_and_enum_case_default_arguments() {
  _ = WithSubscript()[0] // expected-error@:22{{'#isolation' (introduced by a default argument) is not yet supported in debugger expressions}}
  _ = WithCase.c() // expected-error@:17{{'#isolation' (introduced by a default argument) is not yet supported in debugger expressions}}
}

#endif
