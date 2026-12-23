// RUN: %target-run-simple-swift(-Xfrontend  -disable-availability-checking) | %FileCheck %s

// UNSUPPORTED: use_os_stdlib
// UNSUPPORTED: back_deployment_runtime

// REQUIRES: executable_test
// REQUIRES: PTRSIZE=64

// Integer value parameters outside the 32-bit signed range must work
// end-to-end in the interpreter: parsing, code generation, mangling, and
// the runtime value metadata.

struct Foo<let N: Int> {
  func describe() -> Int { N }
}

// A generic function receives N as a runtime value parameter, so these
// calls exercise the full runtime path for large values. N must appear in
// the function signature (here, in the parameter type).

func printN<let N: Int>(_ foo: Foo<N>) {
  print("N: \(N)")
}

// CHECK: N: 2147483649
printN(Foo<2_147_483_649>())

// CHECK: N: -2147483649
printN(Foo< -2_147_483_649>())

// CHECK: N: 4294967296
printN(Foo<4_294_967_296>())

// CHECK: N: 9223372036854775807
printN(Foo<9_223_372_036_854_775_807>())

// CHECK: N: -9223372036854775808
printN(Foo< -9_223_372_036_854_775_808>())

// CHECK: N: 0
printN(Foo<0>())

// Bound-generic instances carry the value in their type.

// CHECK: describe: 2147483649
print("describe: \(Foo<2_147_483_649>().describe())")

// CHECK: describe: -9223372036854775808
print("describe: \(Foo< -9_223_372_036_854_775_808>().describe())")

// 64-bit arguments produce distinct runtime metadata.

// CHECK: distinct
if Foo<2_147_483_648>.self == Foo<2_147_483_649>.self {
  print("same")
} else {
  print("distinct")
}
