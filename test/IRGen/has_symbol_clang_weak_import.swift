// RUN: %empty-directory(%t)
// RUN: %target-swift-frontend -emit-irgen %s -I %t -I %S/Inputs/has_symbol -module-name test | %FileCheck %s
// RUN: %target-swift-frontend -emit-module -emit-module-path %t/has_symbol_inlinable_clang.swiftmodule -parse-as-library %S/Inputs/has_symbol/has_symbol_inlinable_clang.swift -I %S/Inputs/has_symbol
// RUN: %target-swift-frontend -emit-ir -O %s -I %t -I %S/Inputs/has_symbol -module-name test -DINLINE | %FileCheck %s --check-prefix=INLINE

// UNSUPPORTED: OS=windows-msvc

// The module is not imported @_weakLinked, so only declarations that Clang
// considers weak imported are weakly linked.
import has_symbol_helper_clang

// CHECK-DAG: @clangGlobalVar = external global i32
// CHECK-DAG: @clangWeakImportGlobalVar = extern_weak global i32

public func testClangDecls() {
  // CHECK: %{{[0-9]+}} = call i1 @"$sSo24clangWeakImportGlobalVars5Int32VvpTwS"()
  if #_hasSymbol(clangWeakImportGlobalVar) {}

  // Ordinary uses of a strongly linked variable remain strong.
  _ = clangGlobalVar
}

// --- clangWeakImportGlobalVar ---
// CHECK: define linkonce_odr hidden i1 @"$sSo24clangWeakImportGlobalVars5Int32VvpTwS"() #1{{( comdat)?}} {
// CHECK:   [[RES:%.*]] = icmp ne ptr @clangWeakImportGlobalVar, null
// CHECK:   ret i1 [[RES]]

// Sema accepts a query of a strongly linked declaration in the body of an
// inlinable function, because a client that links the declaration weakly may
// inline it. In this module, the declaration is assumed to be present.
// CHECK-LABEL: define {{.*}} @"$s4test0A9InlinableyyF"()
@inlinable public func testInlinable() {
  // CHECK-NOT: call i1 @"$sSo9clangFuncyys5Int32VFTwS"()
  // CHECK-NOT: call i1 @"$sSo14clangGlobalVars5Int32VvpTwS"()
  // CHECK: call i1 @"$sSo24clangWeakImportGlobalVars5Int32VvpTwS"()
  // CHECK-NOT: call i1 @"$sSo9clangFuncyys5Int32VFTwS"()
  // CHECK-NOT: call i1 @"$sSo14clangGlobalVars5Int32VvpTwS"()
  // CHECK: ret void
  if #_hasSymbol(clangFunc(_:)) {}
  if #_hasSymbol(clangWeakImportGlobalVar) {}
  if #_hasSymbol(clangGlobalVar) {}
}

// CHECK-NOT: @"$sSo9clangFuncyys5Int32VFTwS"
// CHECK-NOT: @"$sSo14clangGlobalVars5Int32VvpTwS"

#if INLINE
import has_symbol_inlinable_clang

// The same is true of a query in the body of an inlinable function from a
// module that links the declaration weakly.
// INLINE-LABEL: define {{.*}} @"$s4test0A28InlinedFromWeakLinkingModuleSbyF"()
// INLINE-NEXT:  entry:
// INLINE-NEXT:    ret i1 true
// INLINE-NOT:   @"$sSo9clangFuncyys5Int32VFTwS"
public func testInlinedFromWeakLinkingModule() -> Bool {
  return inlinableQueryOfClangFunc()
}
#endif
