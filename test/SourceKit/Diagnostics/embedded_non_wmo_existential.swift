// Check that SourceKit doesn't crash in mandatory linking when the primary
// file erases a class to an existential whose conformance is declared in
// another file of an Embedded Swift module. SourceKit only SILGens the
// primary file, so that witness table is never emitted.

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// RUN: %sourcekitd-test -req=diags %t/User.swift -- %t/User.swift %t/Toggleable.swift -enable-experimental-feature Embedded -wmo -target %target-cpu-apple-macos14 | %FileCheck %s

// REQUIRES: embedded_stdlib
// REQUIRES: OS=macosx
// REQUIRES: swift_feature_Embedded

//--- Toggleable.swift

protocol Toggleable: AnyObject {
  func toggle()
}

final class Shutter: Toggleable {
  var isOn = false
  func toggle() { isOn.toggle() }
}

//--- User.swift

struct User {
  var shutters: [Shutter] = []

  func target(at index: Int) -> (any Toggleable)? {
    shutters[index]
  }
}

// SIL diagnostics that don't depend on linking still run.
func useBeforeInit() -> Int {
  let x: Int
  return x
}

// CHECK:      key.diagnostics: [
// CHECK-NEXT:   {
// CHECK:          key.description: "constant 'x' used before being initialized",
// CHECK-NEXT:     key.diagnostics: [
// CHECK-NEXT:       {
// CHECK:              key.description: "constant defined here"
// CHECK-NEXT:       }
// CHECK-NEXT:     ]
// CHECK-NEXT:   }
// CHECK-NEXT: ]
