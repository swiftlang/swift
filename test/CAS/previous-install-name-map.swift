// REQUIRES: OS=macosx

/// Check that the file passed to -previous-module-installname-map-file is
/// captured by the dependency scanner and can be read in a cached compilation.

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// RUN: %target-swift-frontend -scan-dependencies -module-name Test -module-cache-path %t/clang-module-cache -O \
// RUN:   -disable-implicit-string-processing-module-import -disable-implicit-concurrency-module-import \
// RUN:   %t/main.swift -o %t/deps.json -cache-compile-job -cas-path %t/cas \
// RUN:   -previous-module-installname-map-file %t/install-name-map.json \
// RUN:   -scanner-prefix-map-paths %t /^tmp

// RUN: %{python} %S/Inputs/SwiftDepsExtractor.py %t/deps.json Test casFSRootID > %t/main.casid
// RUN: %cache-tool print-include-tree-list -cas-path %t/cas @%t/main.casid | %FileCheck %s --check-prefix=FS
// FS: /^tmp/install-name-map.json

// RUN: %{python} %S/../../utils/swift-build-modules.py --cas %t/cas %swift_frontend_plain %t/deps.json -o %t/MyApp.cmd

// RUN: %target-swift-frontend-plain -module-name Test -O -parse-as-library \
// RUN:   -c -o %t/main.o -cache-compile-job -cas-path %t/cas \
// RUN:   -disable-implicit-string-processing-module-import -disable-implicit-concurrency-module-import \
// RUN:   -emit-tbd -emit-tbd-path %t/main.tbd -tbd-install_name test \
// RUN:   -previous-module-installname-map-file /^tmp/install-name-map.json \
// RUN:   /^tmp/main.swift @%t/MyApp.cmd
// RUN: %llvm-nm %t/main.tbd | %FileCheck %s

// CHECK: $ld$previous$/System/Previous/macOS/ToasterKit.dylib$$1$1.0$10.15$_$s10ToasterKit5toastyyF$

//--- main.swift
@available(macOS 10.8, *)
@_originallyDefinedIn(module: "ToasterKit", macOS 10.15)
public func toast() {}

//--- install-name-map.json
[
  {
    "module": "ToasterKit",
    "platforms": ["macOS"],
    "install_name": "/System/Previous/macOS/ToasterKit.dylib"
  }
]
