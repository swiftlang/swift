// RUN: %empty-directory(%t)
// RUN: %target-build-swift %s -module-name UnavailableDefaultImplementation -emit-module -emit-module-path %t/
// RUN: %target-swift-symbolgraph-extract -module-name UnavailableDefaultImplementation -I %t -pretty-print -output-dir %t
// RUN: %FileCheck %s --input-file %t/UnavailableDefaultImplementation.symbols.json
// RUN: %FileCheck %s --input-file %t/UnavailableDefaultImplementation.symbols.json --check-prefix=UNAVAILABLE

public protocol P {
  func foo()
}

extension P {
  public func foo() {}

  @available(*, unavailable)
  public func bar() {}
}

// CHECK: "precise": "s:32UnavailableDefaultImplementation1PPAAE3fooyyF::SYNTHESIZED::s:32UnavailableDefaultImplementation1SV"
// UNAVAILABLE-NOT: 3baryyF
public struct S: P {}
