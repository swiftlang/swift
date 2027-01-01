// RUN: %target-swift-emit-silgen-ossa -o /dev/null -enable-sil-opaque-values -sdk %S/Inputs -I %S/Inputs -enable-source-import -enable-experimental-feature CollectionLiteralsWithOwnership %s
// RUN: %target-swift-emit-silgen -sdk %S/Inputs -I %S/Inputs -enable-source-import -enable-experimental-feature CollectionLiteralsWithOwnership %s | %FileCheck %s

// REQUIRES: objc_interop
// REQUIRES: swift_feature_CollectionLiteralsWithOwnership

// An imported empty dictionary default argument uses Dictionary's consuming
// initializer. The caller-side default argument isn't part of the body of the
// function that contains the call, so the closure passed to the initializer
// gets its discriminator separately.

import gizmo

// Each closure has its own discriminator.
// CHECK-LABEL: sil hidden [ossa] @$s47default_arguments_imported_consuming_dictionary21testNonnullDictionary5gizmoySo5GizmoC_tF
// CHECK: function_ref @$s47default_arguments_imported_consuming_dictionary21testNonnullDictionary5gizmoySo5GizmoC_tFS2icfU_
// CHECK: function_ref @$s47default_arguments_imported_consuming_dictionary21testNonnullDictionary5gizmoySo5GizmoC_tFyys11AnyHashableVn_ypntXEXEOfU0_
// CHECK: function_ref @$sSD25dictionaryLiteralCapacity27initializingByAppendingWithSDyxq_GSi_yyxn_q_ntXEqd__YKXEOtqd__YKcs5ErrorRd__lufC
// CHECK: objc_method {{%[0-9]+}}, #Gizmo.doTheThing!foreign
// CHECK: function_ref @$s47default_arguments_imported_consuming_dictionary21testNonnullDictionary5gizmoySo5GizmoC_tFyys11AnyHashableVn_ypntXEXEOfU1_
// CHECK: function_ref @$sSD25dictionaryLiteralCapacity27initializingByAppendingWithSDyxq_GSi_yyxn_q_ntXEqd__YKXEOtqd__YKcs5ErrorRd__lufC
// CHECK: objc_method {{%[0-9]+}}, #Gizmo.doTheThing!foreign
func testNonnullDictionary(gizmo: Gizmo) {
  let closure = { (x: Int) in x + 1 }
  _ = closure(1)
  gizmo.doTheThing()
  gizmo.doTheThing()
}
