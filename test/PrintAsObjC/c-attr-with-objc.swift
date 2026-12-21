/// Ensure we print @c and @_cdecl only once.

// RUN: %empty-directory(%t)

/// Generate cdecl.h
// RUN: %target-swift-frontend(mock-sdk: %clang-importer-sdk) \
// RUN:   %s -emit-module -verify -o %t -emit-module-doc \
// RUN:   -emit-objc-header-path %t/cdecl.h \
// RUN:   -disable-objc-attr-requires-foundation-module

/// Check cdecl.h directly
// RUN: %FileCheck %s --input-file %t/cdecl.h
// RUN: %check-in-clang %t/cdecl.h
// RUN: %check-in-clang-c %t/cdecl.h -Wnullable-to-nonnull-conversion
// RUN: %check-in-clang-cxx %t/cdecl.h

// REQUIRES: objc_interop

@c(cFunc)
func cFunc() { }
// CHECK: cFunc(void){{.*}};
// CHECK-NOT: cFunc

/// The class would break C parsing if printed in wrong block
@objc
class ObjCClass {}

@_cdecl("objcFunc")
func objcFunc() -> ObjCClass! { return ObjCClass() }
// CHECK: objcFunc(void){{.*}};
// CHECK-NOT: objcFunc
