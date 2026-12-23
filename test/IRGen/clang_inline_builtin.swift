// Use -emit-irgen: the always-inliner would otherwise inline the GNU inline
// bodies and hide the call sites we are checking.
// RUN: %target-swift-frontend -emit-irgen -import-objc-header %S/Inputs/clang_inline_builtin.h %s \
// RUN:   | %FileCheck %s --implicit-check-not=testFunction.inline --implicit-check-not=memcpy.inline.

// See Inputs/clang_inline_builtin.h for background.

// Every call to an inline builtin must be redirected to the `.inline` clone,
// not just the first one.
// CHECK-LABEL: define {{.*}}11test_memcpy
func test_memcpy(_ dst: UnsafeMutableRawPointer, _ src: UnsafeRawPointer,
                 _ n: Int) {
  // CHECK-NOT: call {{.*}} @memcpy(
  // CHECK: call {{.*}} @memcpy.inline(
  memcpy(dst, src, n)
  // CHECK-NOT: call {{.*}} @memcpy(
  // CHECK: call {{.*}} @memcpy.inline(
  memcpy(dst, src, n)
  // CHECK: ret void
}

// The clone calls the real memcpy (possibly as an LLVM intrinsic), and does not
// recurse into itself.
// CHECK-LABEL: define internal ptr @memcpy.inline(
// CHECK-NOT: @memcpy.inline(
// CHECK: call {{.*}} @{{(llvm\.memcpy\.[[:alnum:].]+|memcpy)}}(
// CHECK-NOT: @memcpy.inline(
// CHECK: {{^}}}

// A function with a GNU inline body that is not a builtin is called by its own
// name.
// CHECK-LABEL: define {{.*}}16callTestFunction
func callTestFunction() -> Int32 {
  // CHECK: call {{.*}} @testFunction(
  return testFunction(1)
  // CHECK: ret i32
}

// CHECK-LABEL: define available_externally {{.*}}@testFunction(
