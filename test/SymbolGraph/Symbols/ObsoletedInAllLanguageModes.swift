// RUN: %empty-directory(%t)
// RUN: %target-build-swift %s -module-name ObsoletedInAllLanguageModes -emit-module -emit-module-path %t/
// RUN: %target-swift-symbolgraph-extract -module-name ObsoletedInAllLanguageModes -I %t -pretty-print -output-dir %t
// RUN: %FileCheck %s --input-file %t/ObsoletedInAllLanguageModes.symbols.json
// RUN: %FileCheck %s --input-file %t/ObsoletedInAllLanguageModes.symbols.json --check-prefix=OBSOLETED

// Symbols obsoleted in every supported language mode are dropped.
// The oldest language mode, Swift 4, has an effective language version of 4.1.50.

// OBSOLETED-NOT: "obsoletedInSwift3()"
@available(swift, obsoleted: 3.0)
public func obsoletedInSwift3() {}
// OBSOLETED-NOT: "obsoletedInSwift4()"
@available(swift, obsoleted: 4.0)
public func obsoletedInSwift4() {}
// OBSOLETED-NOT: "obsoletedInSwift4_1()"
@available(swift, obsoleted: 4.1)
public func obsoletedInSwift4_1() {}
// CHECK-DAG: "title": "obsoletedInSwift4_2()"
@available(swift, obsoleted: 4.2)
public func obsoletedInSwift4_2() {}
// CHECK-DAG: "title": "obsoletedInSwift5()"
@available(swift, obsoleted: 5.0)
public func obsoletedInSwift5() {}

public protocol P {
  func requirement()
}

extension P {
  public func requirement() {}

  @available(swift, obsoleted: 3.0)
  public func obsoletedDefault() {}
}

// OBSOLETED-NOT: obsoletedDefault
// CHECK-DAG: "precise": "s:27ObsoletedInAllLanguageModes1PPAAE11requirementyyF::SYNTHESIZED::s:27ObsoletedInAllLanguageModes1SV"
public struct S: P {}
