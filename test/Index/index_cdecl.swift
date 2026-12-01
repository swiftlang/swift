// RUN: %empty-directory(%t)
// RUN: split-file --leading-lines %s %t

// A '@c' or '@_cdecl' function has the USR clang gives to a C function with
// that name, both at its definition and at references to it from Swift.
// RUN: %target-swift-ide-test -print-indexed-symbols -source-filename %t/CDecl.swift | %FileCheck %s

// The USRs match declarations of the functions in C and C++ headers.
// RUN: c-index-test core -print-source-symbols -- -x c %t/cdecl.h | %FileCheck %s -check-prefix=CLANG
// RUN: c-index-test core -print-source-symbols -- -x c++ %t/cdecl.h | %FileCheck %s -check-prefix=CLANG

//--- cdecl.h
#ifdef __cplusplus
extern "C" {
#endif

void underscoredCDecl(int);
void renamedCFunc(void);
void cFunc(void);

#ifdef __cplusplus
}
#endif

// CLANG: function/C | underscoredCDecl | c:@F@underscoredCDecl |
// CLANG: function/C | renamedCFunc | c:@F@renamedCFunc |
// CLANG: function/C | cFunc | c:@F@cFunc |

//--- CDecl.swift
// CHECK: [[@LINE+2]]:13 | function(public)/Swift | underscoredCDecl(_:) | c:@F@underscoredCDecl | Def
@_cdecl("underscoredCDecl")
public func underscoredCDecl(_: Int32) {}

// CHECK: [[@LINE+2]]:13 | function(public)/Swift | swiftName() | c:@F@renamedCFunc | Def
@c(renamedCFunc)
public func swiftName() {}

// CHECK: [[@LINE+2]]:13 | function(public)/Swift | cFunc() | c:@F@cFunc | Def
@c
public func cFunc() {}

// CHECK: [[@LINE+1]]:13 | function(public)/Swift | swiftFunc() | s:{{.*}} | Def
public func swiftFunc() {
  // CHECK: [[@LINE+1]]:3 | function/Swift | underscoredCDecl(_:) | c:@F@underscoredCDecl | Ref,Call
  underscoredCDecl(1)
  // CHECK: [[@LINE+1]]:3 | function/Swift | swiftName() | c:@F@renamedCFunc | Ref,Call
  swiftName()
}

struct S {
  // CHECK: [[@LINE+1]]:8 | instance-method(internal)/Swift | method() | s:{{.*}} | Def
  func method() {}
}
