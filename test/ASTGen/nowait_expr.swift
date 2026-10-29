// RUN: %empty-directory(%t)

// RUN: %target-swift-frontend-dump-parse \
// RUN:   -enable-experimental-feature OnewayCalls \
// RUN:   -enable-experimental-feature ParserASTGen \
// RUN:   | %sanitize-address > %t/astgen.ast

// RUN: %target-swift-frontend-dump-parse \
// RUN:   -enable-experimental-feature OnewayCalls \
// RUN:   | %sanitize-address > %t/cpp-parser.ast

// RUN: %diff -u %t/astgen.ast %t/cpp-parser.ast

// RUN: %target-typecheck-verify-swift -target %target-swift-6.2-abi-triple \
// RUN:   -enable-experimental-feature OnewayCalls \
// RUN:   -enable-experimental-feature ParserASTGen

// REQUIRES: concurrency
// REQUIRES: swift_swift_parser
// REQUIRES: swift_feature_ParserASTGen
// REQUIRES: swift_feature_OnewayCalls

// rdar://116686158
// UNSUPPORTED: asan

// ASTGen generates a 'nowait' call expression like the C++ parser, and 'nowait'
// stays usable as an identifier where it does not start a call

actor Worker {
  func tick() {}
  func log(_ line: String) {}

  func nowaitToSelf() {
    nowait self.tick()
  }
}

@MainActor func ping() {}

func onewayCalls(_ worker: Worker, _ line: String) {
  nowait worker.tick()
  nowait worker.log(line)
  nowait ping()
}

func nowaitAsIdentifier() {
  let nowait = 1
  _ = nowait
}

func nowait(_ value: Int) {}

func callFunctionNamedNowait() {
  nowait(1)
}
