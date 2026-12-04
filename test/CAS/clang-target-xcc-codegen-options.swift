// REQUIRES: OS=macosx

// Check that '-Xcc' CodeGen options such as '-O2' apply to the Clang decls
// emitted by a cached compile under '-clang-target', as they do without
// caching: 'scale' must not get 'optsize' from the importer's default '-Os'.

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// RUN: %target-swift-frontend -scan-dependencies -module-name Test -O -clang-target %target-triple \
// RUN:   -disable-implicit-string-processing-module-import -disable-implicit-concurrency-module-import \
// RUN:   -cache-compile-job -cas-path %t/cas -module-cache-path %t/clang-module-cache \
// RUN:   -I %t/include %t/test.swift -o %t/deps.json -Xcc -O2

// RUN: %{python} %S/../../utils/swift-build-modules.py --cas %t/cas %swift_frontend_plain %t/deps.json -o %t/MyApp.cmd

// RUN: %target-swift-frontend-plain -emit-ir -module-name Test -O -clang-target %target-triple \
// RUN:   -disable-implicit-string-processing-module-import -disable-implicit-concurrency-module-import \
// RUN:   -cache-compile-job -cas-path %t/cas %t/test.swift @%t/MyApp.cmd -o - | %FileCheck %s

// CHECK: define internal {{.*}}@scale() {{.*}}[[ATTRS:#[0-9]+]]
// CHECK: attributes [[ATTRS]] = {
// CHECK-NOT: optsize
// CHECK-SAME: }

//--- include/module.modulemap
module A {
  header "a.h"
  export *
}

//--- include/a.h
void external(void);
__attribute__((noinline)) static inline void scale(void) { external(); }

//--- test.swift
import A
public func run() { scale() }
