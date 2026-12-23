// RUN: %target-swift-emit-silgen -Xllvm -sil-print-types -enable-sil-opaque-values -module-name main -target %target-swift-5.9-abi-triple %s | %FileCheck %s
// RUN: %target-swift-frontend -emit-sil -enable-sil-opaque-values -sil-verify-all -module-name main -target %target-swift-5.9-abi-triple %s -o /dev/null

// A tuple parameter with an element containing a pack is reassembled in
// memory.

public struct Box<each T> {
  var t: (repeat each T)
}

// CHECK-LABEL: sil [ossa] [opaque] @$s4main17tupleOfPackTuplesyyxxQp_t_q_q_Qp_tt_tRvzRv_r0_lF :
// CHECK:         [[E:%.*]] = alloc_stack [lexical] [var_decl] $((repeat each A), (repeat each B)), let, name "e"
// CHECK:         [[E0:%.*]] = tuple_element_addr [[E]] : {{.*}}, 0
// CHECK:         [[E1:%.*]] = tuple_element_addr [[E]] : {{.*}}, 1
// CHECK:         tuple_pack_element_addr {{%.*}} of [[E0]] : $*(repeat each A)
// CHECK:         tuple_pack_element_addr {{%.*}} of [[E1]] : $*(repeat each B)
// CHECK-LABEL: } // end sil function '$s4main17tupleOfPackTuplesyyxxQp_t_q_q_Qp_tt_tRvzRv_r0_lF'
public func tupleOfPackTuples<each A, each B>(_ e: ((repeat each A), (repeat each B))) {
  _ = e
}

// CHECK-LABEL: sil [ossa] [opaque] @$s4main15intAndPackTupleyySi_xxQp_tt_tRvzlF :
// CHECK:       bb0([[I:%.*]] : $Int, {{%.*}} : $*Pack{repeat each T}):
// CHECK:         [[X:%.*]] = alloc_stack [lexical] [var_decl] $(Int, (repeat each T)), let, name "x"
// CHECK:         [[X0:%.*]] = tuple_element_addr [[X]] : {{.*}}, 0
// CHECK:         [[X1:%.*]] = tuple_element_addr [[X]] : {{.*}}, 1
// CHECK:         store [[I]] to [trivial] [[X0]]
// CHECK:         tuple_pack_element_addr {{%.*}} of [[X1]] : $*(repeat each T)
// CHECK-LABEL: } // end sil function '$s4main15intAndPackTupleyySi_xxQp_tt_tRvzlF'
public func intAndPackTuple<each T>(_ x: (Int, (repeat each T))) {
  _ = x
}

// CHECK-LABEL: sil [ossa] [opaque] @$s4main9intAndBoxyySi_AA0D0VyxxQp_QPGt_tRvzlF :
// CHECK:       bb0([[I:%.*]] : $Int, [[BOX:%.*]] : $*Box<repeat each T>):
// CHECK:         [[X:%.*]] = alloc_stack [lexical] [var_decl] $(Int, Box<repeat each T>), let, name "x"
// CHECK:         [[X0:%.*]] = tuple_element_addr [[X]] : {{.*}}, 0
// CHECK:         [[X1:%.*]] = tuple_element_addr [[X]] : {{.*}}, 1
// CHECK:         store [[I]] to [trivial] [[X0]]
// CHECK:         copy_addr [[BOX]] to [init] [[X1]]
// CHECK-LABEL: } // end sil function '$s4main9intAndBoxyySi_AA0D0VyxxQp_QPGt_tRvzlF'
public func intAndBox<each T>(_ x: (Int, Box<repeat each T>)) {
  _ = x
}

// A tuple without a pack is still formed as a value.
// CHECK-LABEL: sil [ossa] [opaque] @$s4main13intAndGenericyySi_xt_tlF :
// CHECK:       bb0([[I:%.*]] : $Int, [[T:%.*]] : @guaranteed $T):
// CHECK-NOT:     alloc_stack
// CHECK:         [[T_COPY:%.*]] = copy_value [[T]]
// CHECK:         tuple ([[I]] : $Int, [[T_COPY]] : $T)
// CHECK-LABEL: } // end sil function '$s4main13intAndGenericyySi_xt_tlF'
public func intAndGeneric<T>(_ x: (Int, T)) {
  _ = x
}
