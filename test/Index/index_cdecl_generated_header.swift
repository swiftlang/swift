// RUN: %empty-directory(%t)
// RUN: split-file --leading-lines %s %t

// References to C functions declared in the generated header resolve to the
// USRs of the Swift declarations.
// RUN: %target-swift-frontend(mock-sdk: %clang-importer-sdk) -typecheck \
// RUN:   %t/Lib.swift -module-name Lib -emit-clang-header-path %t/Lib.h
// RUN: %FileCheck %s -check-prefix=HEADER --input-file %t/Lib.h
// RUN: %target-swift-ide-test(mock-sdk: %clang-importer-sdk) \
// RUN:   -print-indexed-symbols -source-filename %t/Lib.swift -module-name Lib \
// RUN:   | %FileCheck %s
// RUN: c-index-test core -print-source-symbols -- -x c %t/Client.c -I %t \
// RUN:   -I %clang-include-dir -isysroot %S/../Inputs/clang-importer-sdk \
// RUN:   | %FileCheck %s -check-prefix=CLIENT

//--- Lib.swift
// HEADER-DAG: SWIFT_EXTERN void cFunc(int32_t x) SWIFT_NOEXCEPT SWIFT_SYMBOL_USR("Lib", "c:@F@cFunc");
// CHECK: [[@LINE+2]]:13 | function(public)/Swift | cFunc(_:) | c:@F@cFunc | Def
@c
public func cFunc(_ x: Int32) {}

// HEADER-DAG: SWIFT_EXTERN void renamedCFunc(void) SWIFT_NOEXCEPT SWIFT_SYMBOL_USR("Lib", "c:@F@renamedCFunc");
// CHECK: [[@LINE+2]]:13 | function(public)/Swift | swiftName() | c:@F@renamedCFunc | Def
@c(renamedCFunc)
public func swiftName() {}

//--- Client.c
#include "Lib.h"

void client(void) {
  // CLIENT: [[@LINE+1]]:3 | function/Swift | cFunc | c:@F@cFunc | {{.*}} | Ref,Call
  cFunc(1);
  // CLIENT: [[@LINE+1]]:3 | function/Swift | renamedCFunc | c:@F@renamedCFunc | {{.*}} | Ref,Call
  renamedCFunc();
}
