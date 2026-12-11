// Test that the Clang importer works when Clang wraps its diagnostic client in
// a ChainedDiagnosticConsumer, which happens when additional diagnostic
// consumers are requested, such as serialized diagnostics.
//
// The importer must not assume that the diagnostics engine's client is its own
// ClangDiagnosticConsumer when it loads a module; doing so used to corrupt
// memory and crash.

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// Importing a Clang module (loadModuleClang).
// RUN: %target-swift-frontend -typecheck %t/use.swift -I %t/inc \
// RUN:   -Xcc -fmodules-cache-path=%t/cache1 \
// RUN:   -Xcc -serialize-diagnostics -Xcc %t/importer.dia
// RUN: test -s %t/importer.dia

// Precompiling a module (cloned Clang instance).
// RUN: %target-swift-emit-pcm -module-name Foo -o %t/Foo.pcm \
// RUN:   %t/inc/module.modulemap -Xcc -fmodules-cache-path=%t/cache2 \
// RUN:   -Xcc -serialize-diagnostics -Xcc %t/pcm.dia
// RUN: test -s %t/Foo.pcm

// Precompiling the bridging header (cloned Clang instance).
// RUN: %target-swift-frontend -emit-pch %t/bridge.h -o %t/bridge.pch \
// RUN:   -I %t/inc -Xcc -fmodules-cache-path=%t/cache3 \
// RUN:   -Xcc -serialize-diagnostics -Xcc %t/pch.dia
// RUN: test -s %t/bridge.pch

//--- inc/module.modulemap
module Foo { header "Foo.h" export * }
//--- inc/Foo.h
int foo(void);
//--- bridge.h
#include "Foo.h"
//--- use.swift
import Foo
_ = foo()
