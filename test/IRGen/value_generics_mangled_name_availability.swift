// RUN: %target-swift-frontend -emit-ir -target %target-future-triple %s | %FileCheck %s --check-prefix=CHECK --check-prefix=CHECK-PRESENT 
// RUN: %target-swift-frontend -emit-ir -target %target-swift-6.4-abi-triple %s | %FileCheck %s --check-prefix=CHECK --check-prefix=CHECK-SUPPRESSED 

// REQUIRES: OS=macosx || OS=maccatalyst || OS=ios || OS=tvos || OS=watchos || OS=xros

// The runtime demangler only grew 64-bit support for integer value
// parameters in Swift 6.5. Symbolic type references that embed an integer
// value parameter outside the 32-bit range cannot be demangled by older
// runtimes, so IRGen must fall back to a metadata accessor on older
// deployment targets.

public struct Foo<let N: Int> {}

// Values within the old demangler's 32-bit range always use the symbolic
// reference, regardless of the deployment target.

public struct SmallStruct {
  let foo: Foo<123>
}

// CHECK-LABEL: @"$s40value_generics_mangled_name_availability11SmallStructVMF" = internal constant
// CHECK-PRESENT-SAME: ptr @"symbolic _____y$122_G 40value_generics_mangled_name_availability3FooV"
// CHECK-SUPPRESSED-SAME: ptr @"symbolic _____y$122_G 40value_generics_mangled_name_availability3FooV"

// Values with magnitude >= 2^31 need the Swift 6.5 runtime to round-trip
// through the demangler, so older targets get a metadata accessor instead
// of the symbolic reference.

public struct MyStruct {
  let foo: Foo<2147483649>
}

// CHECK-LABEL: @"$s40value_generics_mangled_name_availability8MyStructVMF" = internal constant
// CHECK-PRESENT-SAME: ptr @"symbolic _____y$2147483648_G 40value_generics_mangled_name_availability3FooV"
// CHECK-SUPPRESSED-SAME: ptr @"get_type_metadata 40value_generics_mangled_name_availability3FooVy$2147483648_G.{{[0-9]+}}"

// A bare IntegerType appears when mangling a `where N == <value>`
// constraint. IRGen can't emit a metadata accessor for a bare integer, so
// it must always stay symbolic on every deployment target.

extension Foo where N == 2147483649 {
  public struct Bar {}
}

// CHECK: @"symbolic $2147483648_"

public struct MyOtherStruct {
  let bar: Foo<2147483649>.Bar
}

// CHECK-LABEL: @"$s40value_generics_mangled_name_availability13MyOtherStructVMF" = internal constant
// CHECK-PRESENT-SAME: ptr @"symbolic _____y$2147483648__G 40value_generics_mangled_name_availability3FooVAASiRVz$2147483648_RszlE3BarV"
// CHECK-SUPPRESSED-SAME: ptr @"get_type_metadata 40value_generics_mangled_name_availability3FooV{{.*}}3BarVy$2147483648__G.{{[0-9]+}}"

// Values >= 2^32 used to silently wrap through the mangler's 32-bit index
// field (Mangler::Index). The mangler now emits them first-class; older
// runtimes still cannot demangle them, so they fall back to a metadata
// accessor.

public struct OverflowStruct {
  let foo: Foo<4294967296>
}

// CHECK-LABEL: @"$s40value_generics_mangled_name_availability14OverflowStructVMF" = internal constant
// CHECK-PRESENT-SAME: ptr @"symbolic _____y$4294967295_G 40value_generics_mangled_name_availability3FooV"
// CHECK-SUPPRESSED-SAME: ptr @"get_type_metadata 40value_generics_mangled_name_availability3FooVy$4294967295_G.{{[0-9]+}}"

// Int.min's magnitude 2^63 does not fit in a signed 64-bit value, so it
// must survive in unsigned arithmetic on the mangling side as well.

public struct MinStruct {
  let foo: Foo<-9223372036854775808>
}

// CHECK-LABEL: @"$s40value_generics_mangled_name_availability9MinStructVMF" = internal constant
// CHECK-PRESENT-SAME: ptr @"symbolic _____y$n9223372036854775807_G 40value_generics_mangled_name_availability3FooV"
// CHECK-SUPPRESSED-SAME: ptr @"get_type_metadata 40value_generics_mangled_name_availability3FooVy$n9223372036854775807_G.{{[0-9]+}}"
