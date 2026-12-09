// An explicitly built Clang module stays usable after its module map is gone,
// even when the compiler asks for the path of the module map.

// RUN: %empty-directory(%t)
// RUN: split-file %s %t
// RUN: %target-swift-emit-pcm -module-name Lib -o %t/Lib.pcm %t/Lib/module.modulemap
// RUN: rm %t/Lib/module.modulemap

// RUN: %target-swift-frontend -typecheck -verify -Xcc -fmodule-file=Lib=%t/Lib.pcm %t/main.swift
// RUN: %target-swift-frontend -typecheck -Xcc -fmodule-file=Lib=%t/Lib.pcm -Rmodule-loading %t/main.swift 2>&1 | %FileCheck %s --implicit-check-not=error:

// CHECK: remark: loaded module 'Lib'; source: '{{.*}}Lib{{/|\\}}module.modulemap', loaded: '{{.*}}Lib.pcm'

//--- Lib/module.modulemap
module Lib {
  header "Lib.h"
  export *
}

//--- Lib/Lib.h
struct Point {
  int x;
  int y;
};

//--- main.swift
import Lib

let p = Point(x: 1, y: 2)
