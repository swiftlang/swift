// RUN: %empty-directory(%t)

// Build the library without the reparentable protocols, and a client
// against it.

// RUN: %target-build-swift -parse-as-library -emit-library -enable-experimental-feature Reparenting \
// RUN:     -emit-module-path %t/ReparentingImplied.swiftmodule -module-name ReparentingImplied -enable-library-evolution %S/Inputs/reparenting_implied.swift -o %t/%target-library-name(ReparentingImplied)
// RUN: %target-codesign %t/%target-library-name(ReparentingImplied)
// RUN: %target-build-swift -lReparentingImplied -module-name main -I %t -L %t %s -o %t/a.out %target-rpath(%t)
// RUN: %target-codesign %t/a.out
// RUN: %target-run %t/a.out | %FileCheck --check-prefix=OLD %s

// Replace the library with one where 'Legacy' is reparented onto 'Consuming',
// which implies a reparented conformance to 'Elements', then run WITHOUT
// rebuilding the client.

// RUN: %target-build-swift -DIncludeNewProtos -parse-as-library -emit-library -enable-experimental-feature Reparenting \
// RUN:     -emit-module-path %t/ReparentingImplied.swiftmodule -module-name ReparentingImplied -enable-library-evolution %S/Inputs/reparenting_implied.swift -o %t/%target-library-name(ReparentingImplied)
// RUN: %target-codesign %t/%target-library-name(ReparentingImplied)
// RUN: %target-run %t/a.out | %FileCheck --check-prefix=NEW %s

// A client built against the new library.

// RUN: %target-build-swift -lReparentingImplied -module-name main -I %t -L %t %s -o %t/b.out %target-rpath(%t)
// RUN: %target-codesign %t/b.out
// RUN: %target-run %t/b.out | %FileCheck --check-prefix=NEW %s

// REQUIRES: executable_test
// UNSUPPORTED: remote_run || device_run

// REQUIRES: swift_feature_Reparenting

import ReparentingImplied

struct S: Legacy, CustomStringConvertible {
  var value: Int
  init(legacy: Int) { value = legacy }
  var description: String { "S(\(value))" }
}

libraryFunc(S.self, 42)

// OLD: old library

// NEW: new library
// NEW-NEXT: S(42)
// NEW-NEXT: Int
// NEW-NEXT: Int
