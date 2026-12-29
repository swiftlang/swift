// RUN: %target-swift-emit-ir %s -I %S/Inputs -cxx-interoperability-mode=default | %FileCheck %s

// REQUIRES: objc_interop

import ClassTemplateWithObjCArgument

public struct HoldsMenu { var p: RetainPtrMenu }
public struct HoldsWindow { var p: RetainPtrWindow }
public struct HoldsMenuPtr { var p: RetainPtrMenuPtr }
public struct HoldsMenuHandler { var h: CompletionHandlerMenu }
public struct HoldsWindowHandler { var h: CompletionHandlerWindow }

// CHECK-DAG: @"$s4main9HoldsMenuVMF" =
// CHECK-DAG: @"$s4main11HoldsWindowVMF" =
// CHECK-DAG: @"$s4main12HoldsMenuPtrVMF" =
// CHECK-DAG: @"$s4main16HoldsMenuHandlerVMF" =
// CHECK-DAG: @"$s4main18HoldsWindowHandlerVMF" =
