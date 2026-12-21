// rdar://195194484
// RUN: %target-typecheck-verify-swift

enum Outcome: Sendable {
  case ran
}

typealias WorkerRunner = @Sendable (Int, Int, Int) async throws -> Outcome

func withEnv(_ body: (Int, Int) async throws -> Void) async throws {}

func testArity() async throws {
  try await withEnv { env, _ in // expected-error {{failed to produce diagnostic for expression; please submit a bug report}}
    let runner: WorkerRunner = { _, _ in
      return .ran
    }
    _ = runner
    _ = env
  }
}
