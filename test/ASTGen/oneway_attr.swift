// RUN: %empty-directory(%t)

// RUN: %target-swift-frontend-dump-parse \
// RUN:   -enable-experimental-feature OnewayCalls \
// RUN:   -enable-experimental-feature ParserASTGen \
// RUN:   | %sanitize-address > %t/astgen.ast

// RUN: %target-swift-frontend-dump-parse \
// RUN:   -enable-experimental-feature OnewayCalls \
// RUN:   | %sanitize-address > %t/cpp-parser.ast

// RUN: %diff -u %t/astgen.ast %t/cpp-parser.ast

// RUN: %target-typecheck-verify-swift \
// RUN:   -target %target-swift-5.7-abi-triple \
// RUN:   -enable-experimental-feature OnewayCalls \
// RUN:   -enable-experimental-feature ParserASTGen

// REQUIRES: concurrency
// REQUIRES: distributed
// REQUIRES: swift_swift_parser
// REQUIRES: swift_feature_ParserASTGen
// REQUIRES: swift_feature_OnewayCalls

// rdar://116686158
// UNSUPPORTED: asan

// The '@oneway' declaration attribute is an ordinary simple attribute, which
// ASTGen handles like the C++ parser.

import Distributed

@available(SwiftStdlib 6.6, *)
protocol Worker: DistributedActor where ActorSystem: DistributedOnewayActorSystem {
  @oneway distributed func tick()
  @oneway distributed func log(_ line: String) async
}

actor LocalWorker {
  // expected-error@+1:3{{'@oneway' can only be applied to a distributed method}}
  @oneway func tick() {}
}
