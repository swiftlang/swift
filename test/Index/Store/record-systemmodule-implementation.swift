// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// Emit Impl, with its .swiftsourceinfo, inside an SDK, so that
// index-while-building a client indexes it as a system module.
// RUN: %empty-directory(%t/SDK/mods)
// RUN: %target-swift-frontend -emit-module -module-name Impl -I %t %t/Impl.swift \
// RUN:   -emit-module-path %t/SDK/mods/Impl.swiftmodule \
// RUN:   -emit-module-source-info-path %t/SDK/mods/Impl.swiftsourceinfo

// Indexing Impl reads the location of its `@implementation` function from the
// .swiftsourceinfo, which is keyed by USR. The function's USR is the USR of the
// C declaration it implements, so finding that declaration must not need the
// function's location, or there's a cycle and the client compile fails
// (#95237).
// RUN: %target-swift-frontend -typecheck -index-system-modules -index-ignore-stdlib \
// RUN:   -index-store-path %t/idx -sdk %t/SDK -I %t -Isystem %t/SDK/mods %t/Client.swift
// RUN: c-index-test core -print-unit %t/idx | %FileCheck %s --check-prefix=UNIT
// RUN: c-index-test core -print-record %t/idx | %FileCheck %s

// UNIT: Unit | system | Impl |
// CHECK: 0:0 | function(public)/Swift | c:@F@add | Def

//--- module.modulemap
module CDecls {
  header "decls.h"
}

//--- decls.h
int add(int a, int b);

//--- Impl.swift
import CDecls

@c @implementation
public func add(_ a: CInt, _ b: CInt) -> CInt { a + b }

//--- Client.swift
import CDecls
import Impl

public func f() -> CInt { add(1, 2) }
