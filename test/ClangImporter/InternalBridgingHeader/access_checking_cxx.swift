// RUN: %target-typecheck-verify-swift -verify-ignore-unrelated -internal-import-bridging-header %S/../Inputs/cxx-bridging-header.h -sdk %clang-importer-sdk -cxx-interoperability-mode=default -I %S/../Inputs

// expected-warning@<unknown> * {{libc not found for }}
// expected-warning@<unknown> * {{libstdc++ not found for }}

public func getRed() -> OuterNS.Color { OuterNS.red }
// expected-error@-1{{function cannot be declared public because its result uses an internal type}}
// expected-note@-2{{enum 'OuterNS' is imported by this file as 'internal' from bridging header}}

public func getX(point: OuterNS.MyPoint) -> Double { point.x }
// expected-error@-1{{function cannot be declared public because its parameter uses an internal type}}
// expected-note@-2{{enum 'OuterNS' is imported by this file as 'internal' from bridging header}}

@inlinable public func useRed() {
  _ = OuterNS.red
  // expected-error@-1{{enum 'OuterNS' is internal and cannot be referenced from an '@inlinable' function}}
  // expected-error@-2{{static property 'red' is internal and cannot be referenced from an '@inlinable' function}}
  // expected-note@<unknown>{{enum 'OuterNS' imported as 'internal' from bridging header}}
  // expected-note@<unknown>{{static property 'red' imported as 'internal' from bridging header}}
}
