// Tests reflecting types nested in extensions whose generic signatures have
// inverse, invertible-conformance, and same-shape requirements.

// RUN: %empty-directory(%t)
// RUN: %target-build-swift -target %target-swift-5.9-abi-triple -lswiftSwiftReflectionTest %s -o %t/reflect_type_in_extension_requirements
// RUN: %target-codesign %t/reflect_type_in_extension_requirements

// RUN: %target-run %target-swift-reflection-test %t/reflect_type_in_extension_requirements | %FileCheck %s

// REQUIRES: reflection_test_support
// REQUIRES: executable_test
// UNSUPPORTED: use_os_stdlib
// UNSUPPORTED: asan

import SwiftReflectionTest

extension Optional where Wrapped: ~Copyable & ~Escapable {
  struct Inverted { let x: UInt8 = 1 }
}

protocol P { associatedtype A: ~Copyable }
struct ConcreteP: P { typealias A = Int }
struct Box<T: P> {}

extension Box where T.A: Copyable {
  struct Conforming { let x: UInt8 = 2 }
}

struct Outer<each T> { struct Inner<each U> {} }

extension Outer.Inner where (repeat (each T, each U)): Any {
  struct SameShape { let x: UInt8 = 3 }
}

reflect(any: Optional<Int>.Inverted())

// CHECK: Reflecting an existential.
// CHECK: Type reference:
// CHECK: (bound_generic_struct (extension in reflect_type_in_extension_requirements):Swift.Optional< where A: ~Swift.Copyable, A: ~Swift.Escapable>.Inverted
// CHECK: Type info:
// CHECK: (struct size=1 alignment=1 stride=1
// CHECK:   (field name=x offset=0

reflect(any: Box<ConcreteP>.Conforming())

// CHECK: Reflecting an existential.
// CHECK: Type reference:
// CHECK: (bound_generic_struct (extension in reflect_type_in_extension_requirements):reflect_type_in_extension_requirements.Box< where A: reflect_type_in_extension_requirements.P, A.reflect_type_in_extension_requirements.P.A: Swift.Copyable>.Conforming
// CHECK: Type info:
// CHECK: (struct size=1 alignment=1 stride=1
// CHECK:   (field name=x offset=0

reflect(any: Outer<Int>.Inner<String>.SameShape())

// CHECK: Reflecting an existential.
// CHECK: Type reference:
// CHECK: (bound_generic_struct (extension in reflect_type_in_extension_requirements):reflect_type_in_extension_requirements.Outer{{.*}}.Inner< where A.shape == A1.shape>.SameShape

doneReflecting()

// CHECK: Done.
