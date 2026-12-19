// A callee-allocated (yield_once_2) coroutine learns from its caller whether it
// is being resumed normally (end_apply) or aborted (abort_apply), and takes the
// matching successor of its `yield`.

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// RUN: %target-swift-frontend -c -enable-callee-allocated-coro-abi -Onone \
// RUN:     -parse-stdlib -module-name Coro %t/Coro.sil -o %t/Coro-Onone.o
// RUN: %target-build-swift -Onone %t/main.swift %t/Coro-Onone.o -o %t/main-Onone
// RUN: %target-codesign %t/main-Onone
// RUN: %target-run %t/main-Onone | %FileCheck %s

// RUN: %target-swift-frontend -c -enable-callee-allocated-coro-abi -O \
// RUN:     -parse-stdlib -module-name Coro %t/Coro.sil -o %t/Coro-O.o
// RUN: %target-build-swift -O %t/main.swift %t/Coro-O.o -o %t/main-O
// RUN: %target-codesign %t/main-O
// RUN: %target-run %t/main-O | %FileCheck %s

// The same with the swiftcorocc convention, where it is supported.
// RUN: %if CPU=arm64 %{ %target-swift-frontend -c -enable-callee-allocated-coro-abi -enable-arm64-corocc -Onone -parse-stdlib -module-name Coro %t/Coro.sil -o %t/Coro-corocc-Onone.o %}
// RUN: %if CPU=arm64 %{ %target-build-swift -Onone %t/main.swift %t/Coro-corocc-Onone.o -o %t/main-corocc-Onone %}
// RUN: %if CPU=arm64 %{ %target-codesign %t/main-corocc-Onone %}
// RUN: %if CPU=arm64 %{ %target-run %t/main-corocc-Onone | %FileCheck %s %}

// RUN: %if CPU=arm64 %{ %target-swift-frontend -c -enable-callee-allocated-coro-abi -enable-arm64-corocc -O -parse-stdlib -module-name Coro %t/Coro.sil -o %t/Coro-corocc-O.o %}
// RUN: %if CPU=arm64 %{ %target-build-swift -O %t/main.swift %t/Coro-corocc-O.o -o %t/main-corocc-O %}
// RUN: %if CPU=arm64 %{ %target-codesign %t/main-corocc-O %}
// RUN: %if CPU=arm64 %{ %target-run %t/main-corocc-O | %FileCheck %s %}

// REQUIRES: executable_test

//--- main.swift

@_silgen_name("resumed") public func resumed() { print("resumed") }
@_silgen_name("unwound") public func unwound() { print("unwound") }

@_silgen_name("run_end") func runEnd()
@_silgen_name("run_abort") func runAbort()
@_silgen_name("run_forward_end") func runForwardEnd()
@_silgen_name("run_forward_abort") func runForwardAbort()
@_silgen_name("run_inlinable_end") func runInlinableEnd()
@_silgen_name("run_inlinable_abort") func runInlinableAbort()

print("end")
runEnd()
// CHECK-LABEL: end
// CHECK-NEXT:  resumed

print("abort")
runAbort()
// CHECK-LABEL: abort
// CHECK-NEXT:  unwound

// A coroutine that forwards to another passes the flag along.
print("forward end")
runForwardEnd()
// CHECK-LABEL: forward end
// CHECK-NEXT:  resumed
// CHECK-NEXT:  resumed

print("forward abort")
runForwardAbort()
// CHECK-LABEL: forward abort
// CHECK-NEXT:  unwound
// CHECK-NEXT:  unwound

// The same, for a coroutine that can be inlined at -O.
print("inlinable end")
runInlinableEnd()
// CHECK-LABEL: inlinable end
// CHECK-NEXT:  resumed

print("inlinable abort")
runInlinableAbort()
// CHECK-LABEL: inlinable abort
// CHECK-NEXT:  unwound

//--- Coro.sil

sil_stage canonical

import Builtin

sil @resumed : $@convention(thin) () -> ()
sil @unwound : $@convention(thin) () -> ()

sil [noinline] @coro : $@yield_once_2 @convention(thin) () -> @yields Builtin.Int32 {
bb0:
  %i = integer_literal $Builtin.Int32, 1
  yield %i : $Builtin.Int32, resume bb1, unwind bb2
bb1:
  %f = function_ref @resumed : $@convention(thin) () -> ()
  %r = apply %f() : $@convention(thin) () -> ()
  %ret = tuple ()
  return %ret : $()
bb2:
  %g = function_ref @unwound : $@convention(thin) () -> ()
  %u = apply %g() : $@convention(thin) () -> ()
  unwind
}

// Forwards its own resumption kind to @coro.
sil [noinline] @forward : $@yield_once_2 @convention(thin) () -> @yields Builtin.Int32 {
bb0:
  %c = function_ref @coro : $@yield_once_2 @convention(thin) () -> @yields Builtin.Int32
  (%y, %token, %allocation) = begin_apply %c() : $@yield_once_2 @convention(thin) () -> @yields Builtin.Int32
  yield %y : $Builtin.Int32, resume bb1, unwind bb2
bb1:
  end_apply %token as $()
  dealloc_stack %allocation : $*Builtin.SILToken
  %f = function_ref @resumed : $@convention(thin) () -> ()
  %r = apply %f() : $@convention(thin) () -> ()
  %ret = tuple ()
  return %ret : $()
bb2:
  abort_apply %token
  dealloc_stack %allocation : $*Builtin.SILToken
  %g = function_ref @unwound : $@convention(thin) () -> ()
  %u = apply %g() : $@convention(thin) () -> ()
  unwind
}

sil @run_end : $@convention(thin) () -> () {
bb0:
  %f = function_ref @coro : $@yield_once_2 @convention(thin) () -> @yields Builtin.Int32
  (%y, %token, %allocation) = begin_apply %f() : $@yield_once_2 @convention(thin) () -> @yields Builtin.Int32
  end_apply %token as $()
  dealloc_stack %allocation : $*Builtin.SILToken
  %ret = tuple ()
  return %ret : $()
}

sil @run_abort : $@convention(thin) () -> () {
bb0:
  %f = function_ref @coro : $@yield_once_2 @convention(thin) () -> @yields Builtin.Int32
  (%y, %token, %allocation) = begin_apply %f() : $@yield_once_2 @convention(thin) () -> @yields Builtin.Int32
  abort_apply %token
  dealloc_stack %allocation : $*Builtin.SILToken
  %ret = tuple ()
  return %ret : $()
}

sil @run_forward_end : $@convention(thin) () -> () {
bb0:
  %f = function_ref @forward : $@yield_once_2 @convention(thin) () -> @yields Builtin.Int32
  (%y, %token, %allocation) = begin_apply %f() : $@yield_once_2 @convention(thin) () -> @yields Builtin.Int32
  end_apply %token as $()
  dealloc_stack %allocation : $*Builtin.SILToken
  %ret = tuple ()
  return %ret : $()
}

sil @run_forward_abort : $@convention(thin) () -> () {
bb0:
  %f = function_ref @forward : $@yield_once_2 @convention(thin) () -> @yields Builtin.Int32
  (%y, %token, %allocation) = begin_apply %f() : $@yield_once_2 @convention(thin) () -> @yields Builtin.Int32
  abort_apply %token
  dealloc_stack %allocation : $*Builtin.SILToken
  %ret = tuple ()
  return %ret : $()
}

sil @inlinable_coro : $@yield_once_2 @convention(thin) () -> @yields Builtin.Int32 {
bb0:
  %i = integer_literal $Builtin.Int32, 1
  yield %i : $Builtin.Int32, resume bb1, unwind bb2
bb1:
  %f = function_ref @resumed : $@convention(thin) () -> ()
  %r = apply %f() : $@convention(thin) () -> ()
  %ret = tuple ()
  return %ret : $()
bb2:
  %g = function_ref @unwound : $@convention(thin) () -> ()
  %u = apply %g() : $@convention(thin) () -> ()
  unwind
}

sil @run_inlinable_end : $@convention(thin) () -> () {
bb0:
  %f = function_ref @inlinable_coro : $@yield_once_2 @convention(thin) () -> @yields Builtin.Int32
  (%y, %token, %allocation) = begin_apply %f() : $@yield_once_2 @convention(thin) () -> @yields Builtin.Int32
  end_apply %token as $()
  dealloc_stack %allocation : $*Builtin.SILToken
  %ret = tuple ()
  return %ret : $()
}

sil @run_inlinable_abort : $@convention(thin) () -> () {
bb0:
  %f = function_ref @inlinable_coro : $@yield_once_2 @convention(thin) () -> @yields Builtin.Int32
  (%y, %token, %allocation) = begin_apply %f() : $@yield_once_2 @convention(thin) () -> @yields Builtin.Int32
  abort_apply %token
  dealloc_stack %allocation : $*Builtin.SILToken
  %ret = tuple ()
  return %ret : $()
}
