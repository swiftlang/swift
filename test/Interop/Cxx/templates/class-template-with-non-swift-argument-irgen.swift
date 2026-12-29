// RUN: %target-swift-emit-ir %s -I %S/Inputs -cxx-interoperability-mode=default | %FileCheck %s

// Specializations whose template arguments have no Swift spelling used to get
// the same Swift name, and therefore the same mangled name. Storing two of them
// in Swift types made IRGen emit two field descriptors under one symbol name.

import ClassTemplateWithNonSwiftArgument

public struct HoldsIntMemberPtr { var b: BoxIntMemberPtr }
public struct HoldsFloatMemberPtr { var b: BoxFloatMemberPtr }
public struct HoldsMethodPtr { var b: BoxMethodPtr }
public struct HoldsConstMethodPtr { var b: BoxConstMethodPtr }
public struct HoldsAtomicInt { var b: BoxAtomicInt }
public struct HoldsAtomicLong { var b: BoxAtomicLong }

// CHECK-DAG: @"$s4main17HoldsIntMemberPtrVMF" =
// CHECK-DAG: @"$s4main19HoldsFloatMemberPtrVMF" =
// CHECK-DAG: @"$s4main14HoldsMethodPtrVMF" =
// CHECK-DAG: @"$s4main19HoldsConstMethodPtrVMF" =
// CHECK-DAG: @"$s4main14HoldsAtomicIntVMF" =
// CHECK-DAG: @"$s4main15HoldsAtomicLongVMF" =
