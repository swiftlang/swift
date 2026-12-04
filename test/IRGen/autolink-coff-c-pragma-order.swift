// Verify that
// 1. linker directives for the `#pragma comment`s in imported C headers are
//    emitted in the order of the pragmas, regardless of whether the header
//    a. belongs to a Clang module
//    b. is a bridging header or
//    c. is a precompiled bridging header,
// 2. every LLVM module of a multi-threaded compilation includes them.

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// 1.a: A Clang module.
// RUN: %swift -module-name Swift -target x86_64-unknown-windows-msvc -I %t/Inputs -emit-ir %t/main.swift -parse-stdlib -parse-as-library -disable-legacy-type-info | %FileCheck %s -check-prefix=CHECK-MODULE

// 1.b: A Clang module and a bridging header.
// RUN: %swift -module-name Swift -target x86_64-unknown-windows-msvc -I %t/Inputs -import-objc-header %t/Inputs/bridging.h -emit-ir %t/main.swift -parse-stdlib -parse-as-library -disable-legacy-type-info | %FileCheck %s -check-prefix=CHECK-HEADER

// 1.c: A Clang module and a precompiled bridging header.
// RUN: %swift -module-name Swift -target x86_64-unknown-windows-msvc -emit-pch -o %t/bridging.pch %t/Inputs/bridging.h
// RUN: %swift -module-name Swift -target x86_64-unknown-windows-msvc -I %t/Inputs -import-objc-header %t/bridging.pch -emit-ir %t/main.swift -parse-stdlib -parse-as-library -disable-legacy-type-info | %FileCheck %s -check-prefix=CHECK-PCH

// 2: One LLVM module per source file. Only one of the files imports the module.
// RUN: %swift -module-name Swift -target x86_64-unknown-windows-msvc -I %t/Inputs -emit-ir %t/main.swift %t/other.swift -o %t/main.ll -o %t/other.ll -num-threads 2 -parse-stdlib -parse-as-library -disable-legacy-type-info
// RUN: %FileCheck %s -check-prefix=CHECK-MODULE < %t/main.ll
// RUN: %FileCheck %s -check-prefix=CHECK-MODULE < %t/other.ll

// REQUIRES: CODEGENERATOR=X86

// CHECK-MODULE: !llvm.linker.options = !{![[FIRST:[0-9]+]], ![[SECOND:[0-9]+]], ![[THIRD:[0-9]+]]}
// CHECK-MODULE: ![[FIRST]] = !{!"/DEFAULTLIB:first.lib"}
// CHECK-MODULE: ![[SECOND]] = !{!"/include:second"}
// CHECK-MODULE: ![[THIRD]] = !{!"/DEFAULTLIB:third.lib"}

// CHECK-HEADER: !llvm.linker.options = !{![[FIRST:[0-9]+]], ![[SECOND:[0-9]+]], ![[THIRD:[0-9]+]], ![[BRIDGING:[0-9]+]]}
// CHECK-HEADER: ![[FIRST]] = !{!"/DEFAULTLIB:first.lib"}
// CHECK-HEADER: ![[SECOND]] = !{!"/include:second"}
// CHECK-HEADER: ![[THIRD]] = !{!"/DEFAULTLIB:third.lib"}
// CHECK-HEADER: ![[BRIDGING]] = !{!"/DEFAULTLIB:bridging.lib"}

// CHECK-PCH: !llvm.linker.options = !{![[BRIDGING:[0-9]+]], ![[FIRST:[0-9]+]], ![[SECOND:[0-9]+]], ![[THIRD:[0-9]+]]}
// CHECK-PCH: ![[BRIDGING]] = !{!"/DEFAULTLIB:bridging.lib"}
// CHECK-PCH: ![[FIRST]] = !{!"/DEFAULTLIB:first.lib"}
// CHECK-PCH: ![[SECOND]] = !{!"/include:second"}
// CHECK-PCH: ![[THIRD]] = !{!"/DEFAULTLIB:third.lib"}

//--- Inputs/module.modulemap
module Pragmas {
  header "pragmas.h"
  export *
}

//--- Inputs/pragmas.h
struct Before {
  int x;
};
#pragma comment(lib, "first")
void between(void);
#pragma comment(linker, "/include:second")
#pragma comment(user, "not a linker directive")
#pragma comment(lib, "third")
typedef int After;

//--- Inputs/bridging.h
void beforeBridging(void);
#pragma comment(lib, "bridging")
void afterBridging(void);

//--- main.swift
import Pragmas

//--- other.swift
public func other() {}
