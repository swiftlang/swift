// RUN: %target-swift-emit-silgen -module-name sy -enable-experimental-feature SingleYieldFunctions %s | %FileCheck %s

// REQUIRES: swift_feature_SingleYieldFunctions

struct Holder {
  var text: String
  var count: Int

  // CHECK-LABEL: sil hidden [ossa] @$s2sy6HolderV9ownedTextySSnXyyF : $@yield_once_2 @convention(method) (@guaranteed Holder) -> @yields @owned String {
  // CHECK:       bb0([[SELF:%.*]] : @guaranteed $Holder):
  // CHECK-NEXT:    debug_value [[SELF]]
  // CHECK-NEXT:    [[TEXT:%.*]] = struct_extract [[SELF]], #Holder.text
  // CHECK-NEXT:    [[COPY:%.*]] = copy_value [[TEXT]]
  // CHECK-NEXT:    yield [[COPY]], resume bb1, unwind bb2
  // CHECK:       bb1:
  // CHECK-NEXT:    end_formal_scope [[SELF]]
  // CHECK-NEXT:    tuple ()
  // CHECK-NEXT:    return
  // CHECK:       bb2:
  // CHECK-NEXT:    end_formal_scope [[SELF]]
  // CHECK-NEXT:    unwind
  // CHECK-LABEL: } // end sil function '$s2sy6HolderV9ownedTextySSnXyyF'
  func ownedText() -> yield String {
    yield text
  }

  // CHECK-LABEL: sil hidden [ossa] @$s2sy6HolderV12borrowedTextySSXyyF : $@yield_once_2 @convention(method) (@guaranteed Holder) -> @yields @guaranteed String {
  // CHECK:       bb0([[SELF:%.*]] : @guaranteed $Holder):
  // CHECK-NEXT:    debug_value [[SELF]]
  // CHECK-NEXT:    [[TEXT:%.*]] = struct_extract [[SELF]], #Holder.text
  // CHECK-NEXT:    yield [[TEXT]], resume bb1, unwind bb2
  // CHECK-LABEL: } // end sil function '$s2sy6HolderV12borrowedTextySSXyyF'
  func borrowedText() -> yield borrow String {
    yield text
  }

  // CHECK-LABEL: sil hidden [ossa] @$s2sy6HolderV10ownedCountySinXyyF : $@yield_once_2 @convention(method) (@guaranteed Holder) -> @yields Int {
  func ownedCount() -> yield Int {
    yield count
  }
}

// CHECK-LABEL: sil hidden [ossa] @$s2sy12ownedGenericyyxnXyxlF : $@yield_once_2 @convention(thin) <T> (@in_guaranteed T) -> @yields @in T {
// CHECK:       bb0([[T:%.*]] : $*T):
// CHECK-NEXT:    debug_value [[T]]
// CHECK-NEXT:    [[TMP:%.*]] = alloc_stack $T
// CHECK-NEXT:    copy_addr [[T]] to [init] [[TMP]]
// CHECK-NEXT:    yield [[TMP]], resume bb1, unwind bb2
// CHECK:       bb1:
// CHECK-NEXT:    dealloc_stack [[TMP]]
// CHECK-NEXT:    end_formal_scope [[T]]
// CHECK-NEXT:    tuple ()
// CHECK-NEXT:    return
// CHECK:       bb2:
// CHECK-NEXT:    dealloc_stack [[TMP]]
// CHECK-NEXT:    end_formal_scope [[T]]
// CHECK-NEXT:    unwind
// CHECK-LABEL: } // end sil function '$s2sy12ownedGenericyyxnXyxlF'
func ownedGeneric<T>(_ t: T) -> yield T {
  yield t
}

// CHECK-LABEL: sil hidden [ossa] @$s2sy15borrowedGenericyyxXyxlF : $@yield_once_2 @convention(thin) <T> (@in_guaranteed T) -> @yields @in_guaranteed T {
func borrowedGeneric<T>(_ t: T) -> yield borrow T {
  yield t
}

// CHECK-LABEL: sil hidden [ossa] @$s2sy13yieldConsumedyySSnXySSnF : $@yield_once_2 @convention(thin) (@owned String) -> @yields @owned String {
// CHECK:         [[VALUE:%.*]] = load [take] {{%.*}}
// CHECK-NEXT:    [[COPYABLE:%.*]] = moveonlywrapper_to_copyable [owned] [[VALUE]]
// CHECK-NEXT:    yield [[COPYABLE]], resume bb1, unwind bb2
// CHECK-LABEL: } // end sil function '$s2sy13yieldConsumedyySSnXySSnF'
func yieldConsumed(_ x: consuming String) -> yield String {
  yield x
}

struct Resource: ~Copyable {
  var name: String
}

// CHECK-LABEL: sil hidden [ossa] @$s2sy12makeResourceyyAA0C0VnXySSF : $@yield_once_2 @convention(thin) (@guaranteed String) -> @yields @owned Resource {
// CHECK:         [[RESOURCE:%.*]] = apply {{%.*}}({{%.*}}, {{%.*}}) : $@convention(method) (@owned String, @thin Resource.Type) -> @owned Resource
// CHECK-NEXT:    yield [[RESOURCE]], resume bb1, unwind bb2
// CHECK:       bb1:
// CHECK-NEXT:    end_formal_scope
// CHECK-NEXT:    tuple ()
// CHECK-NEXT:    return
// CHECK:       bb2:
// CHECK-NEXT:    end_formal_scope
// CHECK-NEXT:    unwind
// CHECK-LABEL: } // end sil function '$s2sy12makeResourceyyAA0C0VnXySSF'
func makeResource(_ name: String) -> yield Resource {
  yield Resource(name: name)
}
