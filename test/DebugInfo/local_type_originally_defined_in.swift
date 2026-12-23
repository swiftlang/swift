// RUN: %empty-directory(%t)
// RUN: %target-swift-frontend -emit-module -emit-module-path %t/local_type_originally_defined_in_other.swiftmodule %S/Inputs/local_type_originally_defined_in_other.swift
// RUN: %target-swift-frontend -I%t -g -emit-ir %s -o - | %FileCheck %s

// Look up the local types by the names in their debug info.
// RUN: %target-swift-frontend -I%t -g -emit-module -module-name local_type_originally_defined_in -emit-module-path %t/local_type_originally_defined_in.swiftmodule %s
// RUN: sed -ne '/\/\/ *DEMANGLE-TYPE: /s/\/\/ *DEMANGLE-TYPE: *//p' < %s > %t/input
// RUN: %lldb-moduleimport-test %t/local_type_originally_defined_in.swiftmodule -type-from-mangled=%t/input | %FileCheck %s --check-prefix=CHECK-TYPE

// Look up the local types by their USRs, which don't respect
// @_originallyDefinedIn.
// RUN: sed -ne '/\/\/ *DEMANGLE-DECL: /s/\/\/ *DEMANGLE-DECL: *//p' < %s > %t/input
// RUN: %lldb-moduleimport-test %t/local_type_originally_defined_in.swiftmodule -decl-from-mangled=%t/input | %FileCheck %s --check-prefix=CHECK-DECL
// REQUIRES: OS=macosx

import local_type_originally_defined_in_other

public func definedInOtherModule() {
  let s = Sheep()
  // CHECK-DAG: DICompositeType(tag: DW_TAG_structure_type, {{.*}}"$s4Barn5SheepCD
}
public func localTypeAliasTest(horse: Horse) {
  // The local type mangling for 'A' mentions 'Horse', which is mangled
  // using its original module name in debug info.
  typealias A = Int

  let info = UnsafeMutablePointer<A>.allocate(capacity: 1)
  _ = info
  // CHECK-DAG: name: "$s32local_type_originally_defined_in0A13TypeAliasTest5horsey4Barn5HorseV_tF1AL_aD"
}

// DEMANGLE-TYPE: $s32local_type_originally_defined_in0A13TypeAliasTest5horsey4Barn5HorseV_tF1AL_aD
// CHECK-TYPE: {{^}}A{{$}}


public func localTypeTest(horse: Horse) {
  // The local type mangling for 'LocalStruct' mentions 'Horse', which is
  // mangled using its original module name in debug info.
  struct LocalStruct {}

  let info = UnsafeMutablePointer<LocalStruct>.allocate(capacity: 1)
  _ = info
  // CHECK-DAG: DICompositeType(tag: DW_TAG_structure_type, {{.*}}: "$s32local_type_originally_defined_in0A8TypeTest5horsey4Barn5HorseV_tF11LocalStructL_VD"
}

// DEMANGLE-TYPE: $s32local_type_originally_defined_in0A8TypeTest5horsey4Barn5HorseV_tF11LocalStructL_VD
// CHECK-TYPE: {{^}}LocalStruct{{$}}

public func localTypeAliasTest() -> Horse {
  typealias B = Int

  let info = UnsafeMutablePointer<B>.allocate(capacity: 1)
  _ = info
  return Horse()
  // CHECK-DAG: name: "$s32local_type_originally_defined_in0A13TypeAliasTest4Barn5HorseVyF1BL_aD"
}

// DEMANGLE-TYPE: $s32local_type_originally_defined_in0A13TypeAliasTest4Barn5HorseVyF1BL_aD
// CHECK-TYPE: {{^}}B{{$}}

public func localTypeAliasTestGeneric<T: Cow>(cow: T) {
  typealias C = Int

  let info = UnsafeMutablePointer<C>.allocate(capacity: 1)
  _ = info
}

extension Horse {
  public func localTypeInExtension() {
    // The local type mangling for 'InExtension' mentions the extended type's
    // original module in debug info, but its current module in USRs.
    struct InExtension {}

    let info = UnsafeMutablePointer<InExtension>.allocate(capacity: 1)
    _ = info
  }
}

// DEMANGLE-TYPE: $s4Barn5HorseV32local_type_originally_defined_inE0C15TypeInExtensionyyF0iJ0L_VD
// CHECK-TYPE: {{^}}InExtension{{$}}

// DEMANGLE-DECL: $s38local_type_originally_defined_in_other5HorseV0a1_b1_c1_d1_E0E0A15TypeInExtensionyyF0iJ0L_V
// CHECK-DECL: {{^}}local_type_originally_defined_in.(file).Horse extension.localTypeInExtension().InExtension{{$}}

@_originallyDefinedIn(module: "Pasture", macOS 2.0)
@available(macOS 1.0, *)
public struct Goat {
  public func localTypeInMethod() {
    // The local type mangling for 'InMethod' mentions the original module of
    // 'Goat' in debug info, but this module in USRs.
    struct InMethod {}

    let info = UnsafeMutablePointer<InMethod>.allocate(capacity: 1)
    _ = info
  }
}

// DEMANGLE-TYPE: $s7Pasture4GoatV17localTypeInMethodyyF0eF0L_VD
// CHECK-TYPE: {{^}}InMethod{{$}}

// DEMANGLE-DECL: $s32local_type_originally_defined_in4GoatV0A12TypeInMethodyyF0hI0L_V
// CHECK-DECL: {{^}}local_type_originally_defined_in.(file).Goat.localTypeInMethod().InMethod{{$}}

public func localTypeInClosure(horse: Horse) {
  let fn = {
    // The local type mangling for 'InClosure' mentions 'Horse' from the
    // signature of the function that encloses the closure.
    struct InClosure {}

    let info = UnsafeMutablePointer<InClosure>.allocate(capacity: 1)
    _ = info
  }
  fn()
}

// DEMANGLE-TYPE: $s32local_type_originally_defined_in0A13TypeInClosure5horsey4Barn5HorseV_tFyycfU_0gH0L_VD
// CHECK-TYPE: {{^}}InClosure{{$}}

// DEMANGLE-DECL: $s32local_type_originally_defined_in0A13TypeInClosure5horsey0a1_b1_c1_d1_E6_other5HorseV_tFyycfU_0gH0L_V
// CHECK-DECL: {{^}}local_type_originally_defined_in.(file).localTypeInClosure(horse:).serialized abstract closure.InClosure{{$}}
