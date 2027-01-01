// RUN: %target-swift-emit-ir %s -module-name main -enable-experimental-feature Embedded -wmo -parse-as-library | %FileCheck %s --check-prefixes=CHECK,NOCAST
// RUN: %target-swift-emit-ir %s -module-name main -enable-experimental-feature Embedded -wmo -parse-as-library -D CAST | %FileCheck %s --check-prefixes=CHECK,CAST

// REQUIRES: optimized_stdlib
// REQUIRES: OS=macosx || OS=linux-gnu || OS=wasip1
// REQUIRES: swift_feature_Embedded
// REQUIRES: embedded_stdlib_default_codegen

// IRGen calls swift_isClassType with the C calling convention. Every module
// gets its own copy of the definition, so make sure that it uses the C calling
// convention regardless of whether the module itself calls the function.

#if CAST
public func castToClassMetatype(_ type: any Any.Type) -> (any AnyObject.Type)? {
  type as? any AnyObject.Type
}
#endif

// CAST: call {{(zeroext )?}}i1 @swift_isClassType(ptr
// NOCAST-NOT: call {{.*}}@swift_isClassType(
// CHECK: define weak_odr {{(protected |hidden |dllexport |dso_local )*(zeroext )?}}i1 @swift_isClassType(ptr
