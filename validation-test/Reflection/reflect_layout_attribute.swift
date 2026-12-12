// RUN: %empty-directory(%t)
// RUN: %target-build-swift -lswiftSwiftReflectionTest %s -o %t/reflect_layout_attribute -target %module-target-future -enable-experimental-feature RawLayout
// RUN: %target-codesign %t/reflect_layout_attribute

// RUN: %target-run %target-swift-reflection-test %t/reflect_layout_attribute | %FileCheck %s --check-prefix=CHECK --check-prefix=CHECK-%target-ptrsize

// REQUIRES: reflection_test_support
// REQUIRES: executable_test
// REQUIRES: swift_feature_RawLayout
// UNSUPPORTED: use_os_stdlib
// UNSUPPORTED: back_deployment_runtime
// UNSUPPORTED: asan

// Check that type type info of structs annotated with @_rawLayout or @_alignment
// are correct.

import SwiftReflectionTest

@_alignment(16)
struct Aligned {
  var x: Int8 = 5
}

@_rawLayout(size: 8, alignment: 8)
struct RawSized: ~Copyable {}

@_rawLayout(like: Int)
struct RawLikeInt: ~Copyable {}

class TestClass {
  var before: Int8 = 1
  var aligned = Aligned()
  var after: Int8 = 2
  let sized = RawSized()
  let likeInt = RawLikeInt()
}

reflect(object: TestClass())

// CHECK-64: Reflecting an object.
// CHECK-64: Type reference:
// CHECK-64: (class reflect_layout_attribute.TestClass)

// CHECK-64: Type info:
// CHECK-64: (class_instance size=56 alignment=16 stride=64 num_extra_inhabitants=0 bitwise_takable=1
// CHECK-64:   (field name=before offset=16
// CHECK-64:   (field name=aligned offset=32
// CHECK-64-NEXT:     (struct size=1 alignment=16 stride=16 num_extra_inhabitants=0 bitwise_takable=1
// CHECK-64-NEXT:       (field name=x offset=0
// CHECK-64:   (field name=after offset=33
// CHECK-64:   (field name=sized offset=40
// CHECK-64-NEXT:     (struct size=8 alignment=8 stride=8 num_extra_inhabitants=0 bitwise_takable=1))
// CHECK-64:   (field name=likeInt offset=48
// CHECK-64-NEXT:     (struct size=8 alignment=8 stride=8 num_extra_inhabitants=0 bitwise_takable=1
// CHECK-64-NEXT:       (field name=_rawLayout offset=0

// CHECK-32: Reflecting an object.
// CHECK-32: Type reference:
// CHECK-32: (class reflect_layout_attribute.TestClass)

// CHECK-32: Type info:
// CHECK-32: (class_instance
// CHECK-32:   (field name=aligned offset={{[0-9]+}}
// CHECK-32-NEXT:     (struct size=1 alignment=16 stride=16 num_extra_inhabitants=0 bitwise_takable=1
// CHECK-32-NEXT:       (field name=x offset=0
// CHECK-32:   (field name=sized offset={{[0-9]+}}
// CHECK-32-NEXT:     (struct size=8 alignment=8 stride=8 num_extra_inhabitants=0 bitwise_takable=1))
// CHECK-32:   (field name=likeInt offset={{[0-9]+}}
// CHECK-32-NEXT:     (struct size=4 alignment=4 stride=4 num_extra_inhabitants=0 bitwise_takable=1
// CHECK-32-NEXT:       (field name=_rawLayout offset=0

class C {}

@_alignment(16)
struct AlignedRef {
  var x: Int8 = 5
  var obj = C()
}

reflect(enumValue: Optional<AlignedRef>.some(AlignedRef()))

// CHECK: Reflecting an enum value.
// CHECK-NEXT: Type reference:
// CHECK-NEXT: (bound_generic_enum Swift.Optional
// CHECK-NEXT:   (struct reflect_layout_attribute.AlignedRef))
// CHECK-NEXT: Value: .some(_)

reflect(enumValue: Optional<AlignedRef>.none)

// CHECK: Reflecting an enum value.
// CHECK-NEXT: Type reference:
// CHECK-NEXT: (bound_generic_enum Swift.Optional
// CHECK-NEXT:   (struct reflect_layout_attribute.AlignedRef))
// CHECK-NEXT: Value: .none

@_alignment(16)
struct AlignedObj {
  var obj = C()
}

enum AlignedMPE {
  case a(AlignedObj)
  case b(AlignedObj)
}

reflect(enumValue: AlignedMPE.b(AlignedObj()))

// CHECK: Reflecting an enum value.
// CHECK-NEXT: Type reference:
// CHECK-NEXT: (enum reflect_layout_attribute.AlignedMPE)
// CHECK-NEXT: Value: .b(_)

doneReflecting()

// CHECK: Done.
