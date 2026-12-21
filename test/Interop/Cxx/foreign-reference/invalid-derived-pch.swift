// Make sure the compiler does not crash when emitting a bridging PCH with
// errors allowed for a header that contains an invalid C++ decl that inherits
// from a foreign reference type. This can happen during IDE indexing.

// RUN: %empty-directory(%t)
// RUN: %target-swift-frontend -emit-pch -o %t/invalid-derived.pch \
// RUN:   %S/Inputs/invalid-derived.h -cxx-interoperability-mode=default \
// RUN:   -Xcc -Xclang -Xcc -fallow-pch-with-compiler-errors 2>&1 | %FileCheck %s

// CHECK: error: field has incomplete type 'Incomplete'
