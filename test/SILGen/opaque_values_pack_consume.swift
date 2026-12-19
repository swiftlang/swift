// RUN: %target-swift-emit-silgen -Xllvm -sil-print-types -enable-sil-opaque-values -module-name main -target %target-swift-5.9-abi-triple %s | %FileCheck %s
// RUN: %target-swift-frontend -emit-sil -enable-sil-opaque-values -sil-verify-all -module-name main -target %target-swift-5.9-abi-triple %s -o /dev/null

// Consuming a stored value whose type contains a pack passes its address to
// the @in parameter.

public struct S<each T> { var t: (repeat each T) }

public struct NC<each T>: ~Copyable { var t: (repeat each T) }

func takeS<each T>(_ s: consuming S<repeat each T>) {}

func takeNC<each T>(_ nc: consuming NC<repeat each T>) {}

// CHECK-LABEL: sil [ossa] [opaque] @$s4main8forwardSyyAA1SVyxxQp_QPGnRvzlF :
// CHECK:         [[TAKE:%.*]] = function_ref @$s4main5takeSyyAA1SVyxxQp_QPGnRvzlF :
// CHECK:         [[ADDR:%.*]] = moveonlywrapper_to_copyable_addr {{%.*}} : $*@moveOnly S<repeat each T>
// CHECK:         apply [[TAKE]]<Pack{repeat each T}>([[ADDR]])
// CHECK-LABEL: } // end sil function '$s4main8forwardSyyAA1SVyxxQp_QPGnRvzlF'
public func forwardS<each T>(_ s: consuming S<repeat each T>) { takeS(s) }

// CHECK-LABEL: sil [ossa] [opaque] @$s4main9forwardNCyyAA0C0VyxxQp_QPGnRvzlF :
// CHECK:         [[MARK:%.*]] = mark_unresolved_non_copyable_value [assignable_but_not_consumable] {{%.*}} : $*NC<repeat each T>
// CHECK:         [[TAKE:%.*]] = function_ref @$s4main6takeNCyyAA0C0VyxxQp_QPGnRvzlF :
// CHECK:         apply [[TAKE]]<Pack{repeat each T}>([[MARK]])
// CHECK-LABEL: } // end sil function '$s4main9forwardNCyyAA0C0VyxxQp_QPGnRvzlF'
public func forwardNC<each T>(_ nc: consuming NC<repeat each T>) { takeNC(nc) }
