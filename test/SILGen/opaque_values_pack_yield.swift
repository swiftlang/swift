// RUN: %target-swift-emit-silgen -Xllvm -sil-print-types -enable-sil-opaque-values -module-name main -target %target-swift-5.9-abi-triple %s | %FileCheck %s
// RUN: %target-swift-frontend -emit-sil -enable-sil-opaque-values -sil-verify-all -module-name main -target %target-swift-5.9-abi-triple %s -o /dev/null

// A yield whose type contains a pack is passed indirectly, except where a
// pattern substitution hides the pack, as in a witness thunk's own type.

public protocol P {
  associatedtype Element
  @_borrowed var element: Element { get }
}

public struct Box<each T> {
  var t: (repeat each T)
}

public struct S<each T>: P {
  var t: (repeat each T)
  public var element: Box<repeat each T> { Box(t: (repeat each t)) }
}

public struct Empty<each T> {}

public struct TrivialS<each T>: P {
  public var element: Empty<repeat each T> { Empty() }
}

public struct C<each T>: Collection {
  var t: (repeat each T)
  public var startIndex: Int { 0 }
  public var endIndex: Int { 0 }
  public subscript(position: Int) -> Box<repeat each T> { Box(t: (repeat each t)) }
  public func index(after i: Int) -> Int { i + 1 }
}

public struct R<each T> {
  var box: Box<repeat each T>
  public var element: Box<repeat each T> {
    _read { yield box }
  }
}

// CHECK-LABEL: sil shared [transparent] [serialized] [thunk] [ossa] [opaque] @$s4main1SVyxxQp_QPGAA1PA2aEP7element7ElementQzvrTW :
// CHECK:       bb0([[SELF:%.*]] : @guaranteed $S<repeat each τ_0_0>):
// CHECK:         [[SELF_ADDR:%.*]] = alloc_stack $S<repeat each τ_0_0>
// CHECK:         [[SELF_BORROW:%.*]] = store_borrow [[SELF]] to [[SELF_ADDR]]
// CHECK:         ([[YIELD_ADDR:%.*]], {{%.*}}) = begin_apply {{%.*}}<Pack{repeat each τ_0_0}>([[SELF_BORROW]])
// CHECK:         [[YIELD:%.*]] = load_borrow [[YIELD_ADDR]]
// CHECK:         yield [[YIELD]] : $Box<repeat each τ_0_0>, resume
// CHECK-LABEL: } // end sil function '$s4main1SVyxxQp_QPGAA1PA2aEP7element7ElementQzvrTW'

// CHECK-LABEL: sil shared [serialized] [ossa] [opaque] @$s4main1SV7elementAA3BoxVyxxQp_QPGvr :
// CHECK:         [[TMP:%.*]] = alloc_stack $Box<repeat each T>
// CHECK:         [[BOX:%.*]] = apply {{%.*}}<Pack{repeat each T}>({{%.*}})
// CHECK:         store [[BOX]] to [init] [[TMP]]
// CHECK:         yield [[TMP]] : $*Box<repeat each T>, resume
// CHECK-LABEL: } // end sil function '$s4main1SV7elementAA3BoxVyxxQp_QPGvr'

// A trivial yield is direct on both sides.
// CHECK-LABEL: sil shared [transparent] [serialized] [thunk] [ossa] [opaque] @$s4main8TrivialSVyxxQp_QPGAA1PA2aEP7element7ElementQzvrTW :
// CHECK:       bb0([[SELF:%.*]] : $TrivialS<repeat each τ_0_0>):
// CHECK:         ([[YIELD:%.*]], {{%.*}}) = begin_apply {{%.*}}<Pack{repeat each τ_0_0}>([[SELF]])
// CHECK:         yield [[YIELD]] : $Empty<repeat each τ_0_0>, resume
// CHECK-LABEL: } // end sil function '$s4main8TrivialSVyxxQp_QPGAA1PA2aEP7element7ElementQzvrTW'

// CHECK-LABEL: sil shared [transparent] [serialized] [thunk] [ossa] [opaque] @$s4main1CVyxxQp_QPGSlAASly7ElementQz5IndexQzcirTW :
// CHECK:       bb0([[POS:%.*]] : $Int, [[SELF:%.*]] : @guaranteed $C<repeat each τ_0_0>):
// CHECK:         [[SELF_ADDR:%.*]] = alloc_stack $C<repeat each τ_0_0>
// CHECK:         [[SELF_BORROW:%.*]] = store_borrow [[SELF]] to [[SELF_ADDR]]
// CHECK:         ([[YIELD_ADDR:%.*]], {{%.*}}) = begin_apply {{%.*}}<Pack{repeat each τ_0_0}>([[POS]], [[SELF_BORROW]])
// CHECK:         [[YIELD:%.*]] = load_borrow [[YIELD_ADDR]]
// CHECK:         yield [[YIELD]] : $Box<repeat each τ_0_0>, resume
// CHECK-LABEL: } // end sil function '$s4main1CVyxxQp_QPGSlAASly7ElementQz5IndexQzcirTW'

// CHECK-LABEL: sil shared [serialized] [ossa] [opaque] @$s4main1CVyAA3BoxVyxxQp_QPGSicir :
// CHECK:         [[TMP:%.*]] = alloc_stack $Box<repeat each T>
// CHECK:         [[BOX:%.*]] = apply {{%.*}}<Pack{repeat each T}>({{%.*}}, {{%.*}})
// CHECK:         store [[BOX]] to [init] [[TMP]]
// CHECK:         yield [[TMP]] : $*Box<repeat each T>, resume
// CHECK-LABEL: } // end sil function '$s4main1CVyAA3BoxVyxxQp_QPGSicir'

// CHECK-LABEL: sil [ossa] [opaque] @$s4main1RV7elementAA3BoxVyxxQp_QPGvr :
// CHECK:         [[TMP:%.*]] = alloc_stack $Box<repeat each T>
// CHECK:         [[BOX:%.*]] = store_borrow {{%.*}} to [[TMP]]
// CHECK:         yield [[BOX]] : $*Box<repeat each T>, resume
// CHECK-LABEL: } // end sil function '$s4main1RV7elementAA3BoxVyxxQp_QPGvr'
