// RUN: %target-swift-frontend %s -emit-ir -g -o - \
// RUN:    -module-name M  -target %target-swift-5.1-abi-triple \
// RUN:    -parse-as-library | %FileCheck %s

// REQUIRES: concurrency
// REQUIRES: PTRSIZE=64

func use<T>(_ t: T) {}
func forceSplit() async {
}
func withGenericArg<T>(_ msg: T) async {
  // This odd debug info is the result of coroutine splitting.
  // CHECK-LABEL: {{^define .*}} @"$s1M14withGenericArgyyxYalF"(
  // CHECK-SAME: ptr swiftasync %[[frame_ptr:.*]], ptr {{.*}}, ptr %[[tau:.*]])
  // CHECK-NEXT: entry:
  // CHECK-NEXT: %[[frame_ptr_alloca:.*]] = alloca ptr,
  // CHECK:      #dbg_declare(ptr %[[frame_ptr_alloca]], ![[MSG:[0-9]+]], !DIExpression(DW_OP_deref, DW_OP_plus_uconst, 24, DW_OP_deref)
  // CHECK:      store ptr %[[frame_ptr]], ptr %[[frame_ptr_alloca]]
  // CHECK:      %[[tau_alloca:.*]] = alloca ptr,
  // CHECK-NEXT: #dbg_declare(ptr %[[tau_alloca]], ![[TAU:[0-9]+]], !DIExpression(),
  // CHECK-NEXT: store ptr %[[tau]], ptr %[[tau_alloca]]

  await forceSplit()
  // CHECK-LABEL: {{^define .*}} @"$s1M14withGenericArgyyxYalFTQ0_"(ptr swiftasync %0)
  // CHECK-DAG: #dbg_declare(ptr %0, ![[MSG_R:[0-9]+]], !DIExpression({{.*}}DW_OP_plus_uconst, {{[0-9]+}}, DW_OP_deref),
  // CHECK-DAG: #dbg_declare(ptr %0, ![[TAU_R:[0-9]+]], !DIExpression({{.*}}DW_OP_deref, DW_OP_plus_uconst, {{[0-9]+}}),
  use(msg)
}

// A String argument is exploded into two values, which are stored in a shadow
// copy, which is spilled into the async context.

// CHECK-LABEL: {{^define .*}} @"$s1M13withStringArgyySSYaF"(
// CHECK:      #dbg_declare(ptr %.debug, ![[S:[0-9]+]], !DIExpression(DW_OP_deref, DW_OP_plus_uconst, 16),
// CHECK-LABEL: {{^define .*}} @"$s1M13withStringArgyySSYaFTQ0_"(
// CHECK:      #dbg_declare(ptr %0, ![[S_R:[0-9]+]], !DIExpression(DW_OP_LLVM_entry_value, 1, DW_OP_deref, DW_OP_plus_uconst, 16),
func withStringArg(_ s: String) async {
  await forceSplit()
  use(s)
}

// Same for the artificial pack count variable.

// CHECK-LABEL: {{^define .*}} @"$s1M8withPackyyxxQpYaRvzlF"(
// CHECK:      #dbg_declare(ptr %.debug, ![[COUNT:[0-9]+]], !DIExpression(DW_OP_deref, DW_OP_plus_uconst, 32),
// CHECK-NEXT: #dbg_declare(ptr %.debug, ![[TS:[0-9]+]], !DIExpression(DW_OP_deref, DW_OP_plus_uconst, 24, DW_OP_deref),
// CHECK-LABEL: {{^define .*}} @"$s1M8withPackyyxxQpYaRvzlFTQ0_"(
// CHECK:      #dbg_declare(ptr %0, ![[COUNT_R:[0-9]+]], !DIExpression(DW_OP_LLVM_entry_value, 1, DW_OP_deref, DW_OP_plus_uconst, 32),
// CHECK-NEXT: #dbg_declare(ptr %0, ![[TS_R:[0-9]+]], !DIExpression(DW_OP_LLVM_entry_value, 1, DW_OP_deref, DW_OP_plus_uconst, 24, DW_OP_deref),
func withPack<each T>(_ ts: repeat each T) async {
  await forceSplit()
  use((repeat each ts))
}
// CHECK-LABEL: {{^define }}
@main struct Main {
  static func main() async {
    await withGenericArg("hello (asynchronously)")
    await withStringArg("hello")
    await withPack(1, "a")
  }
}
// CHECK-DAG: ![[S]] = !DILocalVariable(name: "s", arg: 1,
// CHECK-DAG: ![[S_R]] = !DILocalVariable(name: "s", arg: 1,
// CHECK-DAG: ![[COUNT]] = !DILocalVariable(name: "$pack_count_0",
// CHECK-DAG: ![[TS]] = !DILocalVariable(name: "ts", arg: 1,
// CHECK-DAG: ![[COUNT_R]] = !DILocalVariable(name: "$pack_count_0",
// CHECK-DAG: ![[TS_R]] = !DILocalVariable(name: "ts", arg: 1,
// CHECK-DAG: ![[TAU]] = !DILocalVariable(name: "$\CF\84_0_0",
// CHECK-DAG: ![[MSG]] = !DILocalVariable(name: "msg", arg: 1,
// CHECK-DAG: ![[TAU_R]] = !DILocalVariable(name: "$\CF\84_0_0",
// CHECK-DAG: ![[MSG_R]] = !DILocalVariable(name: "msg", arg: 1,

