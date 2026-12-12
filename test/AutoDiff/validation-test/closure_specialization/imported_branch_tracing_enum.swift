// Specialize branch tracing enums from another module. Both client primary files
// specialize importedBranch<Int>, so their synthesized enum metadata must link.

// Keep the SIL checks available in compile-only and interpreter test runs.
// REQUIRES: executable_test || nonexecutable_test
// RUN: %empty-directory(%t.lib)
// RUN: %target-swift-frontend -O -c -parse-as-library -module-name EnumLibrary -emit-module-path %t.lib/EnumLibrary.swiftmodule %S/../../Inputs/closure_specialization/enum_library.swift -o %t.lib/EnumLibrary.o
// RUN: %target-swift-emit-sil -O -sil-verify-all -module-name src -I %t.lib %S/Inputs/imported_branch_tracing_enum/main.swift -primary-file %s | %FileCheck %s
// RUN: %if executable_test && !interpret %{ %target-run-simple-swift(-O -Xfrontend -sil-verify-all -I %t.lib %S/Inputs/imported_branch_tracing_enum/main.swift %t.lib/EnumLibrary.o) %}

// Specialized branch-tracing enum for importedBranch<Int>.
// CHECK-LABEL:     {{^}}enum _AD__$s11EnumLibrary14importedBranchyS2f_xSbtlF_bb3__Pred__src_0_wrt_0_l_spec_bb2_1_bb1_1_55e3de2454f0cbd7a5ac1ccd58313208 {
// CHECK-NEXT:        case bb2((predecessor: _AD__$s11EnumLibrary14importedBranchyS2f_xSbtlF_bb2__Pred__src_0_wrt_0_l<Int>, ()))
// CHECK:             case bb1((predecessor: _AD__$s11EnumLibrary14importedBranchyS2f_xSbtlF_bb1__Pred__src_0_wrt_0_l<Int>, (Float, Float)))
// CHECK-LABEL:     {{^}}}

// Specialized branch-tracing enum for importedBranch<Double>.
// CHECK-LABEL:     {{^}}enum _AD__$s11EnumLibrary14importedBranchyS2f_xSbtlF_bb3__Pred__src_0_wrt_0_l_spec_bb2_1_bb1_1_b77153be70425e19e3f54d72f2de32bb {
// CHECK-NEXT:        case bb2((predecessor: _AD__$s11EnumLibrary14importedBranchyS2f_xSbtlF_bb2__Pred__src_0_wrt_0_l<Double>, ()))
// CHECK:             case bb1((predecessor: _AD__$s11EnumLibrary14importedBranchyS2f_xSbtlF_bb1__Pred__src_0_wrt_0_l<Double>, (Float, Float)))
// CHECK-LABEL:     {{^}}}

import _Differentiation
import EnumLibrary

@differentiable(reverse, wrt: x)
public func clientInt(_ x: Float, _ flag: Bool) -> Float {
  importedBranch(x, Int(1), flag)
}

@differentiable(reverse, wrt: x)
public func clientDouble(_ x: Float, _ flag: Bool) -> Float {
  importedBranch(x, Double(1), flag)
}
