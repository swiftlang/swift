// RUN: %target-run-simple-swift(-I %S%{fs-sep}Inputs -cxx-interoperability-mode=default -target %target-swift-5.8-abi-triple -Onone)
// RUN: %target-run-simple-swift(-I %S%{fs-sep}Inputs -cxx-interoperability-mode=default -target %target-swift-5.8-abi-triple -O)

// REQUIRES: executable_test

import StdlibUnittest
import ComputedPropertiesFromGettersSetters

var Suite = TestSuite("ComputedPropertiesFromGettersSetters")

Suite.test("value type") {
  var d = Derived()
  d.x = 5
  expectEqual(5, d.x)

  var s = DerivedShadow()
  s.x = 7
  expectEqual(99, s.x)
  expectEqual(7, s.val)
}

Suite.test("FRT") {
  let f = FRT.create()!
  expectEqual(1, f.virt)
  expectEqual(2, f.concrete)
  f.concrete = 5
  expectEqual(5, f.concrete)
}

Suite.test("FRT virtual getter") {
  let o = FRTOverride.create()!
  expectEqual(3, o.virt)
  expectEqual(3, asFRT(o)!.virt)
  o.concrete = 7
  expectEqual(7, o.concrete)
}

runAllTests()
