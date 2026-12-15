// The linker directives for @_originallyDefinedIn, which IRGen computes from
// the declarations, are part of a TBD file that Embedded Swift computes from
// the SIL.

// RUN: %empty-directory(%t)

// The default code generation model can't emit a TBD file, but it still
// validates the symbols computed from the SIL against the IR.
// RUN: %target-swift-frontend -c -o %t/a.o %s -parse-as-library -module-name a -enable-experimental-feature Embedded -validate-tbd-against-ir=all
// RUN: %target-swift-frontend -c -o %t/a.o %s -parse-as-library -module-name a -enable-experimental-feature Embedded -validate-tbd-against-ir=all -O

// RUN: %target-swift-frontend -c -o %t/a.o %s -parse-as-library -module-name a -enable-experimental-feature Embedded -enable-experimental-feature CodeGenerationModel=interface -emit-tbd-path %t/a.tbd -tbd-install_name a -validate-tbd-against-ir=all
// RUN: %FileCheck %s < %t/a.tbd
// RUN: %target-swift-frontend -c -o %t/a.o %s -parse-as-library -module-name a -enable-experimental-feature Embedded -enable-experimental-feature CodeGenerationModel=implementation -emit-tbd-path %t/a-impl.tbd -tbd-install_name a -validate-tbd-against-ir=all

// REQUIRES: swift_feature_Embedded
// REQUIRES: OS=macosx

// CHECK-DAG: "$ld$hide$os1.0$_$e5Other1AVMf"
// CHECK-DAG: "$ld$hide$os1.0$_$e5Other1AVN"
// CHECK-DAG: "$ld$hide$os1.0$_$e5Other1AV1iSivpfi"
// CHECK-DAG: "$ld$hide$os1.0$_$e5Other1FCfD"

@_originallyDefinedIn(module: "Other", macOS 2.0)
@available(macOS 1.0, *)
public struct A {
  let i = 10
}

@_originallyDefinedIn(module: "Other", macOS 2.0)
@available(macOS 1.0, *)
public class F {
  let i = 40
}
