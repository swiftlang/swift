// RUN: %target-swift-frontend %s -emit-irgen -O -g -o - \
// RUN:    -module-name M -target %target-swift-5.9-abi-triple \
// RUN:    -parse-as-library | %FileCheck %s --check-prefix=IRGEN
// RUN: %target-swift-frontend %s -emit-ir -O -g -o - \
// RUN:    -module-name M -target %target-swift-5.9-abi-triple \
// RUN:    -parse-as-library | %FileCheck %s

// REQUIRES: concurrency
// REQUIRES: PTRSIZE=64

// Parameters of optimized async functions are described by a
// #dbg_declare_value, which describes the *value* of the variable, rather
// than the address.

public final class C { var x = 7 }
@inline(never) func use<T>(_ t: T) { print(t) }
@inline(never) func forceSplit() async { await Task.yield() }

@_semantics("optimize.sil.specialize.generic.never")
@inline(never) public func f<T>(_ t: T, _ c: C, _ n: Int) async -> Int {
  use(t)
  await forceSplit()
  use(t)
  return c.x + n
}

// IRGEN-LABEL: define {{.*}} @"$s1M1fySix_AA1CCSitYalF"(
// IRGEN-SAME: ptr swiftasync %0, ptr noalias %1, ptr %2, i64 %3, ptr %T)
// IRGEN-DAG: #dbg_declare_value(ptr %1, ![[T:[0-9]+]], !DIExpression(DW_OP_deref),
// IRGEN-DAG: #dbg_declare_value(ptr %2, ![[C:[0-9]+]], !DIExpression(),
// IRGEN-DAG: #dbg_declare_value(i64 %3, ![[N:[0-9]+]], !DIExpression(),
// IRGEN-DAG: ![[T]] = !DILocalVariable(name: "t", arg: 1
// IRGEN-DAG: ![[C]] = !DILocalVariable(name: "c", arg: 2
// IRGEN-DAG: ![[N]] = !DILocalVariable(name: "n", arg: 3

// In the ramp function, `c` and `n` are their arguments' values, and `t` is in
// memory at its argument.
// CHECK-LABEL: define {{.*}} @"$s1M1fySix_AA1CCSitYalF"(
// CHECK-SAME: ptr swiftasync {{.*}}%0, ptr noalias %1, ptr %2, i64 %3, ptr %T)
// CHECK-DAG: #dbg_value(ptr %1, ![[T0:[0-9]+]], !DIExpression(DW_OP_deref),
// CHECK-DAG: #dbg_value(ptr %2, ![[C0:[0-9]+]], !DIExpression(),
// CHECK-DAG: #dbg_value(i64 %3, ![[N0:[0-9]+]], !DIExpression(),
// In the resume functions, `t` is in memory at the address in its spill slot.
// CHECK-LABEL: define {{.*}} @"$s1M1fySix_AA1CCSitYalFTY0_"(
// CHECK-DAG: #dbg_declare(ptr %0, ![[T1:[0-9]+]], !DIExpression(DW_OP_LLVM_entry_value, 1, DW_OP_plus_uconst, {{[0-9]+}}, DW_OP_deref),
// CHECK-DAG: #dbg_declare(ptr %0, ![[C1:[0-9]+]], !DIExpression(DW_OP_LLVM_entry_value, 1, DW_OP_plus_uconst, {{[0-9]+}}),
// CHECK-DAG: ![[T0]] = !DILocalVariable(name: "t", arg: 1
// CHECK-DAG: ![[C0]] = !DILocalVariable(name: "c", arg: 2
// CHECK-DAG: ![[N0]] = !DILocalVariable(name: "n", arg: 3
// CHECK-DAG: ![[T1]] = !DILocalVariable(name: "t", arg: 1
// CHECK-DAG: ![[C1]] = !DILocalVariable(name: "c", arg: 2
