// RUN: %empty-directory(%t)
// RUN: %target-build-swift -lswiftSwiftReflectionTest %s -o %t/reflect_Enum_MultiPayload_AnyObject
// RUN: %target-codesign %t/reflect_Enum_MultiPayload_AnyObject
// RUN: %target-run %target-swift-reflection-test %t/reflect_Enum_MultiPayload_AnyObject | tee /dev/stderr | %FileCheck %s --check-prefix=CHECK --dump-input=fail
// REQUIRES: reflection_test_support
// REQUIRES: executable_test
// UNSUPPORTED: use_os_stdlib
// UNSUPPORTED: asan

import SwiftReflectionTest

class C {}

// With Objective-C interop, an AnyObject payload may be a tagged pointer, so
// these enums keep their tags in an extra byte. Without it, AnyObject has the
// same spare bits as a native class reference and the tags go in the pointer.
enum TwoAnyObjects {
  case a(AnyObject)
  case b(AnyObject)
}

enum AnyObjectsAndEmpty {
  case a(AnyObject)
  case b(AnyObject)
  case c
}

enum AnyObjectAndClass {
  case a(AnyObject)
  case b(C)
}

struct ObjectAndInt {
  var object: AnyObject
  var int: Int
}

enum StructPayloads {
  case a(ObjectAndInt)
  case b(ObjectAndInt)
}

let c = C()

reflect(enumValue: TwoAnyObjects.b(c))

// CHECK: Reflecting an enum value.
// CHECK-NEXT: Type reference:
// CHECK-NEXT: (enum reflect_Enum_MultiPayload_AnyObject.TwoAnyObjects)
// CHECK-NEXT: Value: .b(_)

reflect(enumValue: AnyObjectsAndEmpty.b(c))

// CHECK: Reflecting an enum value.
// CHECK-NEXT: Type reference:
// CHECK-NEXT: (enum reflect_Enum_MultiPayload_AnyObject.AnyObjectsAndEmpty)
// CHECK-NEXT: Value: .b(_)

reflect(enumValue: AnyObjectsAndEmpty.c)

// CHECK: Reflecting an enum value.
// CHECK-NEXT: Type reference:
// CHECK-NEXT: (enum reflect_Enum_MultiPayload_AnyObject.AnyObjectsAndEmpty)
// CHECK-NEXT: Value: .c

reflect(enumValue: AnyObjectAndClass.b(c))

// CHECK: Reflecting an enum value.
// CHECK-NEXT: Type reference:
// CHECK-NEXT: (enum reflect_Enum_MultiPayload_AnyObject.AnyObjectAndClass)
// CHECK-NEXT: Value: .b(_)

reflect(enumValue: StructPayloads.b(ObjectAndInt(object: c, int: 1)))

// CHECK: Reflecting an enum value.
// CHECK-NEXT: Type reference:
// CHECK-NEXT: (enum reflect_Enum_MultiPayload_AnyObject.StructPayloads)
// CHECK-NEXT: Value: .b(_)

reflect(enumValue: Optional<AnyObjectsAndEmpty>.none)

// CHECK: Reflecting an enum value.
// CHECK-NEXT: Type reference:
// CHECK-NEXT: (bound_generic_enum Swift.Optional
// CHECK-NEXT:   (enum reflect_Enum_MultiPayload_AnyObject.AnyObjectsAndEmpty))
// CHECK-NEXT: Value: .none

reflect(enumValue: Optional<AnyObjectsAndEmpty>.some(.c))

// CHECK: Reflecting an enum value.
// CHECK-NEXT: Type reference:
// CHECK-NEXT: (bound_generic_enum Swift.Optional
// CHECK-NEXT:   (enum reflect_Enum_MultiPayload_AnyObject.AnyObjectsAndEmpty))
// CHECK-NEXT: Value: .some(.c)

doneReflecting()

// CHECK: Done.
