// An in-project C/ObjC header in a `[system]` module map outside the SDK and
// toolchain must still appear in emitted `.d` files so edits trigger Swift
// recompilation. Today Clang drops all `[system]` headers unless
// `-track-system-dependencies` is passed.
// Paired with `test/ClangImporter/modulemap-header-dependency.swift`.
// rdar://143120274.
// XFAIL: *

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// RUN: %target-swift-frontend -typecheck -I %t/sys \
// RUN:   -primary-file %t/UseSys.swift -emit-dependencies-path %t/sys.d
// RUN: %FileCheck --check-prefix=SYS %s < %t/sys.d

// Ensure an in-project `[system]` module-map header is recorded in `.d`.
// SYS: LocalHdr.h

//--- sys/LocalHdr.h
struct LocalSysStruct { int x; };
//--- sys/module.modulemap
module LocalSys [system] { header "LocalHdr.h" export * }
//--- UseSys.swift
import LocalSys
func g(_ s: LocalSysStruct) -> Int32 { s.x }
