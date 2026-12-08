// A client may name its own copy of the shims module map with
// -fmodule-map-file, as the Swift runtime build does for the shims in its
// source tree. That copy must not conflict with the module maps in the
// compiler's resource directory: two explicitly-loaded module maps that
// define the same module are a redefinition error in Clang.

// RUN: %empty-directory(%t)
// RUN: cp -R %test-resource-dir/shims %t/other-shims
// RUN: %target-swift-frontend -typecheck %s -Xcc -fmodule-map-file=%t/other-shims/module.modulemap

// Explicit module builds pass -Xcc -fno-implicit-module-maps to every
// compile, which must not cause the resource directory's module map to be
// loaded alongside the client's copy.
// RUN: cd %t && %target-swiftc_driver -explicit-module-build -c %s -o %t/main.o -module-cache-path %t/mc -Xcc -fmodule-map-file=%t/other-shims/module.modulemap

// REQUIRES: !legacy_swift_driver

import SwiftShims
