// RUN: %target-swift-frontend %s -emit-ir -O -g -o - \
// RUN:    -module-name a -target %target-swift-5.9-abi-triple \
// RUN:    | %FileCheck %s
// REQUIRES: concurrency
// REQUIRES: PTRSIZE=64

// In optimized code, a dynamically sized local in an async function that is
// allocated with swift_task_alloc is described by a #dbg_value of the
// swift_task_alloc result, which is the address of the variable.
// It must have exactly one deref.

// CHECK-LABEL: define {{.*}} void @"$s1a1fyS2iYaF"(
// CHECK:      [[GENERATOR_ADDR:%[0-9]+]] = {{.*}}call swiftcc ptr @swift_task_alloc(
// CHECK-NEXT: #dbg_value(ptr [[GENERATOR_ADDR]], ![[GENERATOR:[0-9]+]], !DIExpression(DW_OP_deref),
// CHECK:      [[RAW_ADDR:%[0-9]+]] = {{.*}}call swiftcc ptr @swift_task_alloc(
// CHECK-NEXT: #dbg_value(ptr [[RAW_ADDR]], ![[RAW:[0-9]+]], !DIExpression(DW_OP_deref),

// CHECK-DAG: ![[GENERATOR]] = !DILocalVariable(name: "$x$generator"
// CHECK-DAG: ![[RAW]] = !DILocalVariable(name: "raw"

@inline(never) func make(_ n: Int) -> AsyncStream<Int> {
  AsyncStream { c in for i in 0..<n { c.yield(i) }; c.finish() }
}
@inline(never) func use<T>(_ t: T) { print(t) }
@inline(never) func g() async { await Task.yield() }

func f(_ n: Int) async -> Int {
  let raw = make(n)
  use(raw)
  await g()
  use(raw)
  var s = 0
  for await x in raw { s += x }
  return s
}

public func entry() async -> Int {
  return await f(3)
}
