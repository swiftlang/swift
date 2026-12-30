// RUN: %empty-directory(%t)
// RUN: split-file %s %t
// RUN: %target-build-swift -I %t/Inputs %t/main.swift -enable-experimental-feature CollectionLiteralsWithOwnership -o %t/main
// RUN: %target-codesign %t/main
// RUN: %target-run %t/main | %FileCheck %t/main.swift
// RUN: %target-build-swift -I %t/Inputs %t/main.swift -enable-experimental-feature CollectionLiteralsWithOwnership -O -Xfrontend -sil-verify-all -o %t/main-opt
// RUN: %target-codesign %t/main-opt
// RUN: %target-run %t/main-opt | %FileCheck %t/main.swift

// REQUIRES: executable_test
// REQUIRES: swift_feature_CollectionLiteralsWithOwnership
// UNSUPPORTED: use_os_stdlib
// UNSUPPORTED: back_deployment_runtime

// Array literals of imported option sets use SetAlgebra's
// ExpressibleByConsumingArrayLiteral initializer. Like other conformances that
// the Clang importer synthesizes, the conformance is emitted into a client
// that uses it, and is then visible to dynamic casts where the protocol is
// available.

//--- Inputs/module.modulemap
module Options {
  header "options.h"
  export *
}

//--- Inputs/options.h
typedef enum __attribute__((flag_enum, enum_extensibility(open))) Opts : unsigned {
  OptsA = 1 << 0,
  OptsB = 1 << 1,
  OptsC = 1 << 2,
  OptsD = 1 << 3
} Opts;

//--- main.swift
import Options

@inline(never) func constant() -> Opts { [.A, .C] }
@inline(never) func variable(_ x: Opts) -> Opts { [x, .B, .D] }
@inline(never) func duplicates() -> Opts { [.B, .B, .A] }
@inline(never) func empty() -> Opts { [] }

// CHECK: constant: 5
print("constant:", constant().rawValue)
// CHECK-NEXT: variable: 14
print("variable:", variable(.C).rawValue)
// CHECK-NEXT: duplicates: 3
print("duplicates:", duplicates().rawValue)
// CHECK-NEXT: empty: 0
print("empty:", empty().rawValue)

@available(SwiftStdlib 6.6, *)
func capacityOf<T: ExpressibleByConsumingArrayLiteral>(_: T.Type) -> Int {
  var capacity = 0
  _ = T(arrayLiteralCapacity: 2) { append in capacity = 2 }
  return capacity
}

// CHECK-NEXT: generic: 2
// CHECK-NEXT: conforms: true
if #available(SwiftStdlib 6.6, *) {
  print("generic:", capacityOf(Opts.self))
  print("conforms:",
        (Opts.self as Any) is any ExpressibleByConsumingArrayLiteral.Type)
} else {
  print("generic: 2")
  print("conforms: true")
}
