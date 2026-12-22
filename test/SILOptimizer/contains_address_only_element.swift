// RUN: %target-swift-frontend -O -emit-sil -parse-as-library -module-name test %s | %FileCheck %s

// REQUIRES: optimized_stdlib

// https://github.com/swiftlang/swift/issues/94715
// A loop over an array of address-only elements must not copy each element into a temporary.

public protocol P {}

public struct Item {
  let p: any P
  let name: String?

  var hasName: Bool { name?.isEmpty == false }
}

// CHECK-LABEL: sil @$s4test8anyNamedySbSayAA4ItemVGF :
// CHECK-NOT:     copy_addr
// CHECK:         struct_element_addr {{%[0-9]+}}, #Item.name
// CHECK-NOT:     copy_addr
// CHECK:       } // end sil function '$s4test8anyNamedySbSayAA4ItemVGF'
public func anyNamed(_ items: [Item]) -> Bool {
  items.contains { $0.hasName }
}

// CHECK-LABEL: sil @$s4test8allNamedySbSayAA4ItemVGF :
// CHECK-NOT:     copy_addr
// CHECK:         struct_element_addr {{%[0-9]+}}, #Item.name
// CHECK-NOT:     copy_addr
// CHECK:       } // end sil function '$s4test8allNamedySbSayAA4ItemVGF'
public func allNamed(_ items: [Item]) -> Bool {
  items.allSatisfy { $0.hasName }
}
// RUN: %target-swift-frontend -enable-sil-opaque-values -O -emit-sil -parse-as-library -module-name test %s > /dev/null
