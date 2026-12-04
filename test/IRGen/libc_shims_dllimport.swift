// The SwiftShims functions which declare a function of the Windows C runtime
// in their own body declare it as the runtime's headers do: when the runtime is
// dynamic, using dllimport. And when the runtime is static, not using it.

// RUN: %target-swift-frontend -emit-ir -parse-as-library -Xcc -D_MT -Xcc -D_DLL %s | %FileCheck %s --check-prefix=DYNAMIC
// RUN: %target-swift-frontend -emit-ir -parse-as-library -Xcc -D_MT -Xcc -U_DLL %s | %FileCheck %s --check-prefix=STATIC

// REQUIRES: OS=windows-msvc

import SwiftShims

public func size(_ pointer: UnsafeRawPointer) -> Int {
  return Int(_swift_stdlib_malloc_size(pointer))
}

public func release(_ pointer: UnsafeMutableRawPointer) {
  _swift_stdlib_free(pointer)
}

// DYNAMIC-DAG: declare dllimport {{.*}}@_msize(
// DYNAMIC-DAG: declare dllimport {{.*}}@free(

// STATIC-NOT: dllimport {{.*}}@_msize(
// STATIC-NOT: dllimport {{.*}}@free(
