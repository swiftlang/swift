// RUN: %empty-directory(%t)
// RUN: %target-build-swift -target %target-swift-5.7-abi-triple %s -o %t/a.out
// RUN: %target-codesign %t/a.out
// RUN: %target-run %t/a.out | %FileCheck %s

// REQUIRES: executable_test
// REQUIRES: concurrency
// REQUIRES: distributed
// UNSUPPORTED: use_os_stdlib
// UNSUPPORTED: back_deployment_runtime

// 'RemoteCallTarget.isOnewayTarget' is public, settable, defaults to false,
// and does not participate in Equatable or Hashable (R14, P:837-839).

import Distributed

@main struct Main {
  static func main() {
    guard #available(SwiftStdlib 6.6, *) else { return }

    var a = RemoteCallTarget("my.target")
    var b = RemoteCallTarget("my.target")
    assert(!a.isOnewayTarget)
    assert(!b.isOnewayTarget)
    assert(a == b)
    assert(a.hashValue == b.hashValue)

    a.isOnewayTarget = true
    assert(a.isOnewayTarget)
    assert(!b.isOnewayTarget)
    assert(a == b)
    assert(a.hashValue == b.hashValue)

    let set: Set<RemoteCallTarget> = [a, b]
    assert(set.count == 1)

    b.isOnewayTarget = true
    assert(a == b)

    // CHECK: OK
    print("OK")
  }
}
