// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// Build a Swift overlay for a Clang module without Embedded Swift.
// RUN: %target-swift-frontend -emit-module -module-name CMod -parse-as-library -wmo -I %t/inc -o %t/mods/CMod.swiftmodule %t/CMod.swift

// Embedded Swift ignores the non-embedded overlay and uses the Clang module,
// both via a bridging header and via an explicit import, and warns once.
// RUN: %target-swift-frontend -emit-ir -parse-as-library -wmo -enable-experimental-feature Embedded -I %t/inc -I %t/mods -import-objc-header %t/bridge.h %t/BridgingHeader.swift -o /dev/null 2>&1 | %FileCheck %s --check-prefix CHECK-WARNING
// RUN: %target-swift-frontend -emit-ir -parse-as-library -wmo -enable-experimental-feature Embedded -I %t/inc -I %t/mods -import-objc-header %t/bridge.h %t/Import.swift -o /dev/null 2>&1 | %FileCheck %s --check-prefix CHECK-WARNING
// RUN: %target-swift-frontend -emit-ir -parse-as-library -wmo -enable-experimental-feature Embedded -I %t/inc -I %t/mods %t/Import.swift -o /dev/null -verify

// CHECK-WARNING: warning: skipping non-embedded Swift module 'CMod' and loading underlying Clang module instead [#NonEmbeddedModuleSkipped]
// CHECK-WARNING-NOT: warning: skipping non-embedded Swift module

// The warning can be upgraded to an error.
// RUN: not %target-swift-frontend -typecheck -parse-as-library -enable-experimental-feature Embedded -I %t/inc -I %t/mods %t/Import.swift -Werror NonEmbeddedModuleSkipped 2>&1 | %FileCheck %s --check-prefix CHECK-ERROR
// CHECK-ERROR: error: skipping non-embedded Swift module 'CMod' and loading underlying Clang module instead [#NonEmbeddedModuleSkipped]

// The overlay's own declarations are not visible in Embedded Swift.
// RUN: not %target-swift-frontend -typecheck -parse-as-library -enable-experimental-feature Embedded -I %t/inc -I %t/mods %t/UseOverlay.swift 2>&1 | %FileCheck %s --check-prefix CHECK-EMBEDDED

// Without Embedded Swift, the overlay is still used.
// RUN: %target-swift-frontend -typecheck -parse-as-library -I %t/inc -I %t/mods %t/UseOverlay.swift

// REQUIRES: swift_feature_Embedded

//--- inc/module.modulemap
module CMod {
  header "cmod.h"
  export *
}

//--- inc/cmod.h
static inline void cmod_func(void) {}

//--- bridge.h
#include "cmod.h"

//--- CMod.swift
@_exported import CMod
public func overlayFunc() {}

//--- BridgingHeader.swift
public func test() {
  cmod_func()
}

//--- Import.swift
import CMod // expected-warning{{skipping non-embedded Swift module 'CMod' and loading underlying Clang module instead}}

public func test() {
  cmod_func()
}

//--- UseOverlay.swift
import CMod

public func test() {
  // CHECK-EMBEDDED-NOT: cannot be imported in embedded Swift mode
  // CHECK-EMBEDDED: cannot find 'overlayFunc' in scope
  overlayFunc()
}
