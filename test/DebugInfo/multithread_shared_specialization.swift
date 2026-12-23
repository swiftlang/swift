// RUN: %empty-directory(%t/src)
// RUN: split-file %s %t/src
// RUN: %gyb %t/src/Large.swift.gyb -o %t/src/Large.swift

// With multi-threaded WMO, a shared specialization must be defined in the IR
// module that calls it, with or without debug info. Debug scopes of inlined
// callees must not make another IR module claim the definition, leaving the
// caller with a declaration that LLVM can't inline.

// RUN: %target-swift-frontend %t/src/Small.swift %t/src/Large.swift -emit-irgen -o %t/Small.ll -o %t/Large.ll -num-threads 2 -O -g -module-name test
// RUN: %FileCheck --check-prefix=CHECK-SMALL %s < %t/Small.ll
// RUN: %FileCheck --check-prefix=CHECK-LARGE %s < %t/Large.ll

// RUN: %target-swift-frontend %t/src/Small.swift %t/src/Large.swift -emit-irgen -o %t/Small.ll -o %t/Large.ll -num-threads 2 -O -gnone -module-name test
// RUN: %FileCheck --check-prefix=CHECK-SMALL %s < %t/Small.ll
// RUN: %FileCheck --check-prefix=CHECK-LARGE %s < %t/Large.ll

//--- Small.swift

// `Int8(clamping:)` is inlined: only debug info refers to the specialized function.
// CHECK-SMALL: define {{.*}} @"$s4test5smallys4Int8VSiF"
// CHECK-SMALL-NOT: call {{.*}} @"$ss17FixedWidthIntegerPsE8clampingxqd___tcSzRd__lufCs4Int8V_SiTt1g5"
public func small(_ k: Int) -> Int8 { Int8(clamping: k) }

//--- Large.swift.gyb

// The 70 branches make `large` too big for `Int8(clamping:)` to be inlined.
// CHECK-LARGE-DAG: call {{.*}} @"$ss17FixedWidthIntegerPsE8clampingxqd___tcSzRd__lufCs4Int8V_SiTt1g5"
// CHECK-LARGE-DAG: define {{.*}} @"$ss17FixedWidthIntegerPsE8clampingxqd___tcSzRd__lufCs4Int8V_SiTt1g5"
public func large(_ x: Int8, _ k: Int) -> Int8 {
  var z = x
% for i in range(70):
  if k == ${i} { z &+= Int8(clamping: k &+ ${i}) }
% end
  return z
}
