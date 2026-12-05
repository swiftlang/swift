// RUN: %target-swift-emit-silgen -Xllvm -sil-print-types -module-name SuperInitAutoclosure %s | %FileCheck %s
// RUN: %target-swift-frontend -emit-sil -sil-verify-all %s -o /dev/null

class Base {
  let argument: Bool
  init(argument: Bool) { self.argument = argument }
}

final class Derived: Base {
  private var value: Int?

  // CHECK-LABEL: sil hidden [ossa] @$s20SuperInitAutoclosure7DerivedC4flag5value{{.*}}tcfc
  // CHECK: [[BOX:%[0-9]+]] = project_box {{.*}} : ${ var Derived }
  // CHECK: [[SELF:%[0-9]+]] = load [take] [[BOX]]
  // CHECK: [[SUPER:%[0-9]+]] = upcast [[SELF]] : $Derived to $Base
  // CHECK-NOT: load [copy] [[BOX]]
  // CHECK: [[COPY:%[0-9]+]] = copy_value [[SUPER]]
  // CHECK: [[CAPTURE:%[0-9]+]] = unchecked_ref_cast [[COPY]] : $Base to $Derived
  // CHECK: partial_apply {{.*}}([[CAPTURE]])
  init(flag: Bool, value: Int?) {
    self.value = value
    super.init(argument: flag && self.value == nil)
  }
}
