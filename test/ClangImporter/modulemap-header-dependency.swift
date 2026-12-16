// Guards baseline `.d` header dependency emission for a non-system module map.
// Paired with `test/ClangImporter/system-modulemap-header-dependency.swift`.

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// RUN: %target-swift-frontend -typecheck -I %t/normal \
// RUN:   -primary-file %t/UseNormal.swift -emit-dependencies-path %t/normal.d
// RUN: %FileCheck --check-prefix=NORMAL %s < %t/normal.d

// Ensure a non-system module-map header is recorded in the `.d` file.
// NORMAL: LocalHdr.h

//--- normal/LocalHdr.h
struct LocalStruct { int x; };
//--- normal/module.modulemap
module LocalNormal { header "LocalHdr.h" export * }
//--- UseNormal.swift
import LocalNormal
func f(_ s: LocalStruct) -> Int32 { s.x }
