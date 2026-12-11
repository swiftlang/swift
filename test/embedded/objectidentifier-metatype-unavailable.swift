// RUN: %target-typecheck-verify-swift -enable-experimental-feature Embedded -parse-as-library -verify-ignore-unrelated

// REQUIRES: swift_feature_Embedded

// Type metadata is not unique in Embedded Swift, so an ObjectIdentifier of a
// metatype would not identify the type (rdar://185587733).

class C {}
struct S {}

func identifiers(_ c: C) {
  _ = ObjectIdentifier(c)
  _ = ObjectIdentifier(S.self) // expected-error {{'init(_:)' is unavailable: metatypes do not have a unique identity in embedded Swift; compare metatypes with '==' instead}}
  _ = ObjectIdentifier(C.self) // expected-error {{'init(_:)' is unavailable: metatypes do not have a unique identity in embedded Swift; compare metatypes with '==' instead}}
  _ = ObjectIdentifier(type(of: c)) // expected-error {{'init(_:)' is unavailable: metatypes do not have a unique identity in embedded Swift; compare metatypes with '==' instead}}
}
