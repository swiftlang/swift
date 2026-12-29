// RUN: %target-run-simple-swift | %FileCheck %s
// RUN: %target-run-simple-swift(-O) | %FileCheck %s

// REQUIRES: executable_test
// REQUIRES: objc_interop

import ObjectiveC

// IRGen calls `objc_lookUpClass` to get the metatype of `Protocol`. The calls
// below use the same declaration of the function.
// CHECK: Protocol
print(Protocol.self)

@inline(never)
func lookUp(_ name: String) -> AnyClass? {
  return objc_lookUpClass(name)
}

// The C string must not be released before the call.
// CHECK-NEXT: Optional(NSObject)
print(lookUp("NSObject") as Any)

// The second call must not reuse the result of the first one.
// CHECK-NEXT: nil
print(objc_lookUpClass("RegisteredClass") as Any)
let newClass: AnyClass =
  objc_allocateClassPair(NSObject.self, "RegisteredClass", 0)!
objc_registerClassPair(newClass)
// CHECK-NEXT: Optional(RegisteredClass)
print(objc_lookUpClass("RegisteredClass") as Any)
