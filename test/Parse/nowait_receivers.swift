// RUN: %target-typecheck-verify-swift -target %target-swift-6.2-abi-triple -enable-experimental-feature OnewayCalls

// REQUIRES: concurrency
// REQUIRES: swift_feature_OnewayCalls

// 'nowait' accepts 'super', 'Self', and whitespace-separated parenthesized
// receiver expressions while preserving calls to functions named 'nowait(x)'.

func nowait(_ x: Int) {}

@MainActor
class Base {
  func foo() {}
  static func bar() {}
}

@MainActor
class Sub: Base {
  nonisolated func testSuperAndSelf() {
    nowait super.foo()
    nowait Self.bar()
  }
}

actor MyActor {
  func foo() {}
}

func makeActor() async -> MyActor { MyActor() }

func testParenReceivers(_ a: MyActor?, _ b: MyActor, _ x: Any) async {
  nowait(1)
  nowait (a ?? b).foo()
  nowait (x as! MyActor).foo()
  nowait (await makeActor()).foo()
}
