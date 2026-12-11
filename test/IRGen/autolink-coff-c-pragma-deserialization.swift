// Verify that emitting the linker directive for a `#pragma comment` in a C
// header imported as a module does not deserialize the other top-level
// declarations of the module.

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// Build the PCM first so that the second invocation only reads it.
// RUN: %swift -module-name Swift -target x86_64-unknown-windows-msvc -I %t/Inputs -emit-ir %t/main.swift -parse-stdlib -parse-as-library -disable-legacy-type-info -module-cache-path %t/cache -o /dev/null

// RUN: %empty-directory(%t/stats)
// RUN: %swift -module-name Swift -target x86_64-unknown-windows-msvc -I %t/Inputs -emit-ir %t/main.swift -parse-stdlib -parse-as-library -disable-legacy-type-info -module-cache-path %t/cache -stats-output-dir %t/stats | %FileCheck %s

// If we deserialized all the decls, that would include all the 1024 struct decls
// and 1024 function decls defined below via macro, so in that case we'd have
//     NumMaterializedClangDecls > 1024 + 1024 > 512
// RUN: %{python} %utils/process-stats-dir.py --evaluate 'NumMaterializedClangDecls < 512' %t/stats

// REQUIRES: CODEGENERATOR=X86

// CHECK: !llvm.linker.options = !{![[NEEDLE:[0-9]+]]}
// CHECK: ![[NEEDLE]] = !{!"/DEFAULTLIB:needle.lib"}

//--- Inputs/module.modulemap
module Haystack {
  header "haystack.h"
  export *
}

//--- Inputs/haystack.h
// 2048 top-level declarations around one pragma.
#define DECLS(n) struct S##n { int x; }; void f##n(struct S##n *);
#define DECLS4(n) DECLS(n##0) DECLS(n##1) DECLS(n##2) DECLS(n##3)
#define DECLS16(n) DECLS4(n##0) DECLS4(n##1) DECLS4(n##2) DECLS4(n##3)
#define DECLS64(n) DECLS16(n##0) DECLS16(n##1) DECLS16(n##2) DECLS16(n##3)
#define DECLS256(n) DECLS64(n##0) DECLS64(n##1) DECLS64(n##2) DECLS64(n##3)
#define DECLS512(n) DECLS256(n##0) DECLS256(n##1)
DECLS512(a)
#pragma comment(lib, "needle")
DECLS512(b)

//--- main.swift
import Haystack
