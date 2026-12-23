// RUN: %target-swift-emit-silgen %s -module-name main \
// RUN:   -I %S%{fs-sep}Inputs -cxx-interoperability-mode=default \
// RUN:   -target %target-swift-5.8-abi-triple | %FileCheck %s

import ComputedPropertiesFromGettersSetters

// Accessors of an FRT's computed properties are called directly, since FRTs
// have no Swift vtable.

// CHECK-LABEL: sil hidden [ossa] @{{.*}}8readVirt
// CHECK-NOT:   class_method
// CHECK:       function_ref @{{.*}}4virt{{.*}}vg
// CHECK-NOT:   class_method
// CHECK:       } // end sil function
func readVirt(_ f: FRT) -> CInt { f.virt }

// CHECK-LABEL: sil hidden [ossa] @{{.*}}13writeConcrete
// CHECK-NOT:   class_method
// CHECK:       function_ref @{{.*}}8concrete{{.*}}vs
// CHECK-NOT:   class_method
// CHECK:       } // end sil function
func writeConcrete(_ f: FRT, _ v: CInt) { f.concrete = v }
