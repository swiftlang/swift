// REQUIRES: swift_feature_CxxImplementation

// RUN: %empty-directory(%t)
// RUN: split-file --leading-lines %s %t

// A '@cxx @implementation' function has the USR of the C++ function it
// implements, both at its definition and at references to it from Swift.
// RUN: %target-swift-ide-test -print-indexed-symbols -source-filename %t/CxxImpl.swift -I %t -cxx-interoperability-mode=default -enable-experimental-feature CxxImplementation -target %target-swift-5.8-abi-triple | %FileCheck %s

// RUN: c-index-test core -print-source-symbols -- -x c++ %t/cxx_impl.h | %FileCheck %s -check-prefix=CLANG

//--- module.modulemap
module CxxImpl {
  header "cxx_impl.h"
  requires cplusplus
}

//--- cxx_impl.h
int freeFunc(int);
int overloaded(int);
double overloaded(double);
namespace Outer { int add(int, int); }

struct Base;
void retainBase(Base *_Nonnull);
void releaseBase(Base *_Nonnull);

struct __attribute__((swift_attr("import_reference")))
__attribute__((swift_attr("retain:retainBase")))
__attribute__((swift_attr("release:releaseBase"))) Base {
  virtual int describe();
  int plain();
};

struct Derived : Base {
  int describe() override;
};

// CLANG: function/C | freeFunc | c:@F@freeFunc#I# |
// CLANG: function/C | overloaded | c:@F@overloaded#I# |
// CLANG: function/C | overloaded | c:@F@overloaded#d# |
// CLANG: function/C | add | c:@N@Outer@F@add#I#I# |
// CLANG: instance-method/C++ | describe | c:@S@Base@F@describe# |
// CLANG: instance-method/C++ | plain | c:@S@Base@F@plain# |
// CLANG: instance-method/C++ | describe | c:@S@Derived@F@describe# |

//--- CxxImpl.swift
import CxxImpl

// CHECK: [[@LINE+1]]:34 | function(public)/Swift | freeFunc(_:) | c:@F@freeFunc#I# | Def
@cxx @implementation public func freeFunc(_ x: Int32) -> Int32 { x }

// CHECK: [[@LINE+1]]:34 | function(public)/Swift | overloaded(_:) | c:@F@overloaded#I# | Def
@cxx @implementation public func overloaded(_ x: Int32) -> Int32 { x }
// CHECK: [[@LINE+1]]:34 | function(public)/Swift | overloaded(_:) | c:@F@overloaded#d# | Def
@cxx @implementation public func overloaded(_ x: Double) -> Double { x }

extension Outer {
  // CHECK: [[@LINE+1]]:43 | static-method(public)/Swift | add(_:_:) | c:@N@Outer@F@add#I#I# | Def
  @cxx @implementation public static func add(_ a: Int32, _ b: Int32) -> Int32 { a &+ b }
}

extension Base {
  // CHECK: [[@LINE+1]]:36 | instance-method(public)/Swift | describe() | c:@S@Base@F@describe# | Def
  @cxx @implementation public func describe() -> Int32 { 0 }
  // CHECK: [[@LINE+1]]:36 | instance-method(public)/Swift | plain() | c:@S@Base@F@plain# | Def
  @cxx @implementation public func plain() -> Int32 { 0 }
}

extension Derived {
  // CHECK: [[@LINE+1]]:45 | instance-method(public)/Swift | describe() | c:@S@Derived@F@describe# | Def
  @cxx @implementation public override func describe() -> Int32 { 1 }
}

func use(b: Base) {
  // CHECK: [[@LINE+1]]:7 | function/Swift | freeFunc(_:) | c:@F@freeFunc#I# | Ref,Call
  _ = freeFunc(1)
  // CHECK: [[@LINE+1]]:7 | function/Swift | overloaded(_:) | c:@F@overloaded#d# | Ref,Call
  _ = overloaded(1.0)
  // CHECK: [[@LINE+1]]:13 | static-method/Swift | add(_:_:) | c:@N@Outer@F@add#I#I# | Ref,Call
  _ = Outer.add(1, 2)
  // CHECK: [[@LINE+1]]:9 | instance-method/Swift | describe() | c:@S@Base@F@describe# | Ref,Call
  _ = b.describe()
}
