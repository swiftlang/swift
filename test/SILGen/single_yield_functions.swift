// RUN: %target-swift-emit-silgen-ossa -o /dev/null -enable-sil-opaque-values -module-name sy -enable-experimental-feature SingleYieldFunctions %s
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

func useString(_ s: String) {}
func consumeString(_ s: consuming String) {}
func increment(_ x: inout Int) {}

struct Counter {
  var text: String
  var value: Int

  func ownedText() -> yield String {
    yield text
  }

  func borrowedText() -> yield borrow String {
    yield text
  }

  mutating func mutableValue() -> yield inout Int {
    yield &value
  }
}

// A copyable borrowed value is copied, so the coroutine resumes before the
// callee runs.
// CHECK-LABEL: sil hidden [ossa] @$s2sy20testBorrowedArgumentyyAA7CounterVF : $@convention(thin) (@guaranteed Counter) -> () {
// CHECK:       bb0([[C:%.*]] : @guaranteed $Counter):
// CHECK-NEXT:    debug_value [[C]]
// CHECK-NEXT:    // function_ref
// CHECK-NEXT:    [[FN:%.*]] = function_ref @$s2sy7CounterV12borrowedTextySSXyyF
// CHECK-NEXT:    ([[TEXT:%.*]], [[TOKEN:%.*]], [[ALLOC:%.*]]) = begin_apply [[FN]]([[C]])
// CHECK-NEXT:    [[COPY:%.*]] = copy_value [[TEXT]]
// CHECK-NEXT:    end_apply [[TOKEN]] as $()
// CHECK-NEXT:    // function_ref
// CHECK-NEXT:    [[USE:%.*]] = function_ref @$s2sy9useStringyySSF
// CHECK-NEXT:    apply [[USE]]([[COPY]])
// CHECK-NEXT:    destroy_value [[COPY]]
// CHECK-NEXT:    dealloc_stack [[ALLOC]]
// CHECK-LABEL: } // end sil function '$s2sy20testBorrowedArgumentyyAA7CounterVF'
func testBorrowedArgument(_ c: Counter) {
  useString(c.borrowedText())
}

// The caller owns an owned yield, so it's forwarded without a copy.
// CHECK-LABEL: sil hidden [ossa] @$s2sy17testOwnedArgumentyyAA7CounterVF : $@convention(thin) (@guaranteed Counter) -> () {
// CHECK:       bb0([[C:%.*]] : @guaranteed $Counter):
// CHECK-NEXT:    debug_value [[C]]
// CHECK-NEXT:    // function_ref
// CHECK-NEXT:    [[FN:%.*]] = function_ref @$s2sy7CounterV9ownedTextySSnXyyF
// CHECK-NEXT:    ([[TEXT:%.*]], [[TOKEN:%.*]], [[ALLOC:%.*]]) = begin_apply [[FN]]([[C]])
// CHECK-NEXT:    end_apply [[TOKEN]] as $()
// CHECK-NEXT:    // function_ref
// CHECK-NEXT:    [[CONSUME:%.*]] = function_ref @$s2sy13consumeStringyySSnF
// CHECK-NEXT:    apply [[CONSUME]]([[TEXT]])
// CHECK-NEXT:    dealloc_stack [[ALLOC]]
// CHECK-LABEL: } // end sil function '$s2sy17testOwnedArgumentyyAA7CounterVF'
func testOwnedArgument(_ c: Counter) {
  consumeString(c.ownedText())
}

struct Row: ~Copyable {
  var count: Int
}

struct Table: ~Copyable {
  var row: Row

  borrowing func borrowedRow() -> yield borrow Row {
    yield row
  }
}

func useRow(_ r: borrowing Row) {}

// A noncopyable borrowed value stays borrowed across the call.
// CHECK-LABEL: sil hidden [ossa] @$s2sy21testNoncopyableBorrowyyAA5TableVF : $@convention(thin) (@guaranteed Table) -> () {
// CHECK:         ([[ROW:%.*]], [[TOKEN:%.*]], [[ALLOC:%.*]]) = begin_apply {{%.*}}({{%.*}}) : $@yield_once_2 @convention(method) (@guaranteed Table) -> @yields @guaranteed Row
// CHECK-NEXT:    [[COPY:%.*]] = copy_value [[ROW]]
// CHECK-NEXT:    [[MARK:%.*]] = mark_unresolved_non_copyable_value [no_consume_or_assign] [[COPY]]
// CHECK-NEXT:    [[BORROW:%.*]] = begin_borrow [[MARK]]
// CHECK-NEXT:    // function_ref
// CHECK-NEXT:    [[USE:%.*]] = function_ref @$s2sy6useRowyyAA0C0VF
// CHECK-NEXT:    apply [[USE]]([[BORROW]])
// CHECK-NEXT:    end_borrow [[BORROW]]
// CHECK-NEXT:    destroy_value [[MARK]]
// CHECK-NEXT:    end_apply [[TOKEN]] as $()
// CHECK-NEXT:    dealloc_stack [[ALLOC]]
// CHECK-LABEL: } // end sil function '$s2sy21testNoncopyableBorrowyyAA5TableVF'
func testNoncopyableBorrow(_ t: borrowing Table) {
  useRow(t.borrowedRow())
}

// CHECK-LABEL: sil hidden [ossa] @$s2sy11testGenericyySSF : $@convention(thin) (@guaranteed String) -> () {
// CHECK:         [[FN:%.*]] = function_ref @$s2sy12ownedGenericyyxnXyxlF
// CHECK-NEXT:    ([[ADDR:%.*]], [[TOKEN:%.*]], [[ALLOC:%.*]]) = begin_apply [[FN]]<String>({{%.*}})
// CHECK-NEXT:    [[VALUE:%.*]] = load [take] [[ADDR]]
// CHECK-NEXT:    end_apply [[TOKEN]] as $()
// CHECK-NEXT:    end_borrow
// CHECK-NEXT:    // function_ref
// CHECK-NEXT:    [[USE:%.*]] = function_ref @$s2sy9useStringyySSF
// CHECK-NEXT:    apply [[USE]]([[VALUE]])
// CHECK-NEXT:    destroy_value [[VALUE]]
// CHECK-LABEL: } // end sil function '$s2sy11testGenericyySSF'
func testGeneric(_ s: String) {
  useString(ownedGeneric(s))
}

// A local function passes its captures.
// CHECK-LABEL: sil hidden [ossa] @$s2sy9testLocalyySSF : $@convention(thin) (@guaranteed String) -> () {
// CHECK:       bb0([[S:%.*]] : @guaranteed $String):
// CHECK-NEXT:    debug_value [[S]]
// CHECK-NEXT:    // function_ref
// CHECK-NEXT:    [[FN:%.*]] = function_ref @$s2sy9testLocalyySSF5localL_ySSXyyF
// CHECK-NEXT:    ([[VALUE:%.*]], [[TOKEN:%.*]], [[ALLOC:%.*]]) = begin_apply [[FN]]([[S]])
// CHECK-NEXT:    [[COPY:%.*]] = copy_value [[VALUE]]
// CHECK-NEXT:    end_apply [[TOKEN]] as $()
// CHECK-LABEL: } // end sil function '$s2sy9testLocalyySSF'
func testLocal(_ s: String) {
  func local() -> yield borrow String {
    yield s
  }
  useString(local())
}

// The coroutine resumes before the conditional's scope ends.
// CHECK-LABEL: sil hidden [ossa] @$s2sy11testTernaryySSAA7CounterV_SbtF : $@convention(thin) (@guaranteed Counter, Bool) -> @owned String {
// CHECK:         ([[TEXT:%.*]], [[TOKEN:%.*]], [[ALLOC:%.*]]) = begin_apply {{%.*}}({{%.*}}) : $@yield_once_2 @convention(method) (@guaranteed Counter) -> @yields @guaranteed String
// CHECK-NEXT:    [[COPY:%.*]] = copy_value [[TEXT]]
// CHECK-NEXT:    end_apply [[TOKEN]] as $()
// CHECK-NEXT:    dealloc_stack [[ALLOC]]
// CHECK-NEXT:    br [[JOIN:bb[0-9]+]]([[COPY]])
// CHECK-LABEL: } // end sil function '$s2sy11testTernaryySSAA7CounterV_SbtF'
func testTernary(_ c: Counter, _ flag: Bool) -> String {
  return flag ? c.borrowedText() : ""
}

class Base {
  var count = 0
  func mutableCount() -> yield inout Int { yield &count }
}

protocol Incrementable {
  mutating func requiredValue() -> yield inout Int
}

// MARK: - Variations of yielded type, call site and nesting

final class VKlass {}
struct VNC: ~Copyable { var x = 0 }
struct VPair { var k = VKlass(); var n = 0 }

struct VStore {
  var n = 0
  var k = VKlass()
  var pair = VPair()

  func ownedK() -> yield VKlass { yield k }
  func borrowK() -> yield borrow VKlass { yield k }
  func borrowPair() -> yield borrow VPair { yield pair }
  mutating func inoutN() -> yield inout Int { yield &n }
  mutating func inoutK() -> yield inout VKlass { yield &k }
  mutating func inoutPair() -> yield inout VPair { yield &pair }
  static func ownedStatic() -> yield Int { yield 0 }
}

struct VNCStore: ~Copyable {
  var nc = VNC()
  var optNC: VNC? = VNC()
  borrowing func borrowNC() -> yield borrow VNC { yield nc }
  borrowing func borrowOptNC() -> yield borrow VNC? { yield optNC }
  mutating func inoutNC() -> yield inout VNC { yield &nc }
}

@available(SwiftStdlib 6.2, *)
struct VNCArray: ~Copyable {
  var elements: [2 of VNC] = [VNC(), VNC()]
  borrowing func borrowElements() -> yield borrow [2 of VNC] { yield elements }
}

struct VBox<T> {
  var t: T
  func ownedT() -> yield T { yield t }
  func borrowT() -> yield borrow T { yield t }
  mutating func inoutT() -> yield inout T { yield &t }
}

struct VNCBox<T: ~Copyable>: ~Copyable {
  var t: T
  borrowing func borrowT() -> yield borrow T { yield t }
  mutating func inoutT() -> yield inout T { yield &t }
}

final class VFinal {
  var n = 0
  func borrowN() -> yield borrow Int { yield n }
  func inoutN() -> yield inout Int { yield &n }
}

struct VNCPair: ~Copyable {
  var a = VNC()
  var b = VNC()
}

struct VOuter {
  var store = VStore()
  mutating func inoutStore() -> yield inout VStore { yield &store }
}

func vPassInout(_ x: inout Int) -> yield inout Int { yield &x }
func vPassBorrowNC(_ x: borrowing VNC) -> yield borrow VNC { yield x }
func vPassInoutInt(_ x: inout Int, _ y: Int) -> yield inout Int { yield &x }
func vPassConsumeNC(_ x: consuming VNC, _ y: Int) -> yield VNC { yield x }
func vMakeNC() -> yield VNC { yield VNC() }

func vMakeK() -> VKlass { VKlass() }
func vMakeStore() -> VStore { VStore() }
func vMakeNCValue() -> VNC { VNC() }
func vOther() -> Int { 0 }
func vOther2() -> Int { 1 }
func vUseK(_ k: VKlass) {}
func vBorrowK(_ k: borrowing VKlass, _ y: Int) {}
func vBorrowNC(_ x: borrowing VNC, _ y: Int) {}
func vConsumeNC(_ x: consuming VNC) {}
func vInout(_ x: inout Int, _ y: Int) {}
func vInoutK(_ x: inout VKlass) {}
func vUseT<T>(_ t: T) {}
func vBorrowT<T: ~Copyable>(_ t: borrowing T) {}

// Owned yields.
// CHECK-LABEL: sil hidden [ossa] @$s2sy12vOwnedRValueyyAA6VStoreVF : $@convention(thin) (@guaranteed VStore) -> () {
// CHECK:       bb0([[ARG0:%.*]] : @guaranteed $VStore):
// CHECK:         [[OWNEDK:%.*]] = function_ref @$s2sy6VStoreV6ownedKyAA6VKlassCnXyyF :
// CHECK:         ([[OWNEDK_YIELD:%.*]], [[OWNEDK_TOKEN:%.*]], [[OWNEDK_ALLOC:%.*]]) = begin_apply [[OWNEDK]]([[ARG0]])
// CHECK:         end_apply [[OWNEDK_TOKEN]]
// CHECK:         [[VUSEK:%.*]] = function_ref @$s2sy5vUseKyyAA6VKlassCF :
// CHECK:         [[VUSEK_RESULT:%.*]] = apply [[VUSEK]]([[OWNEDK_YIELD]])
// CHECK-LABEL: } // end sil function '$s2sy12vOwnedRValueyyAA6VStoreVF'
func vOwnedRValue(_ s: VStore) { vUseK(s.ownedK()) }

// CHECK-LABEL: sil hidden [ossa] @$s2sy13vOwnedDiscardyyAA6VStoreVF : $@convention(thin) (@guaranteed VStore) -> () {
// CHECK:       bb0([[ARG0:%.*]] : @guaranteed $VStore):
// CHECK:         [[OWNEDK:%.*]] = function_ref @$s2sy6VStoreV6ownedKyAA6VKlassCnXyyF :
// CHECK:         ([[OWNEDK_YIELD:%.*]], [[OWNEDK_TOKEN:%.*]], [[OWNEDK_ALLOC:%.*]]) = begin_apply [[OWNEDK]]([[ARG0]])
// CHECK:         end_apply [[OWNEDK_TOKEN]]
// CHECK-LABEL: } // end sil function '$s2sy13vOwnedDiscardyyAA6VStoreVF'
func vOwnedDiscard(_ s: VStore) { _ = s.ownedK() }

// CHECK-LABEL: sil hidden [ossa] @$s2sy12vOwnedStaticSiyF : $@convention(thin) () -> Int {
// CHECK:       bb0:
// CHECK:         [[OWNEDSTATIC:%.*]] = function_ref @$s2sy6VStoreV11ownedStaticySinXyyFZ :
// CHECK:         ([[OWNEDSTATIC_YIELD:%.*]], [[OWNEDSTATIC_TOKEN:%.*]], [[OWNEDSTATIC_ALLOC:%.*]]) = begin_apply [[OWNEDSTATIC]]({{%[0-9]+}})
// CHECK:         end_apply [[OWNEDSTATIC_TOKEN]]
// CHECK-LABEL: } // end sil function '$s2sy12vOwnedStaticSiyF'
func vOwnedStatic() -> Int { VStore.ownedStatic() }

// CHECK-LABEL: sil hidden [ossa] @$s2sy15vOwnedNCConsumeyyF : $@convention(thin) () -> () {
// CHECK:       bb0:
// CHECK:         [[VMAKENC:%.*]] = function_ref @$s2sy7vMakeNCyAA3VNCVnXyyF :
// CHECK:         ([[VMAKENC_YIELD:%.*]], [[VMAKENC_TOKEN:%.*]], [[VMAKENC_ALLOC:%.*]]) = begin_apply [[VMAKENC]]()
// CHECK:         end_apply [[VMAKENC_TOKEN]]
// CHECK:         [[VCONSUMENC:%.*]] = function_ref @$s2sy10vConsumeNCyyAA3VNCVnF :
// CHECK:         [[VCONSUMENC_RESULT:%.*]] = apply [[VCONSUMENC]]({{%[0-9]+}})
// CHECK-LABEL: } // end sil function '$s2sy15vOwnedNCConsumeyyF'
func vOwnedNCConsume() { vConsumeNC(vMakeNC()) }

// An owned noncopyable yield belongs to the caller, so the coroutine resumes
// before the value is borrowed.
// CHECK-LABEL: sil hidden [ossa] @$s2sy14vOwnedNCBorrowyyF : $@convention(thin) () -> () {
// CHECK:       bb0:
// CHECK-NEXT:    // function_ref
// CHECK-NEXT:    [[VMAKENC:%.*]] = function_ref @$s2sy7vMakeNCyAA3VNCVnXyyF :
// CHECK-NEXT:    ([[VALUE:%.*]], [[TOKEN:%.*]], [[ALLOC:%.*]]) = begin_apply [[VMAKENC]]()
// CHECK-NEXT:    [[MARK:%.*]] = mark_unresolved_non_copyable_value [consumable_and_assignable] [[VALUE]]
// CHECK-NEXT:    end_apply [[TOKEN]] as $()
// CHECK-NEXT:    // function_ref
// CHECK-NEXT:    [[VOTHER:%.*]] = function_ref @$s2sy6vOtherSiyF :
// CHECK-NEXT:    [[VOTHER_RESULT:%.*]] = apply [[VOTHER]]()
// CHECK-NEXT:    // function_ref
// CHECK-NEXT:    [[VBORROWNC:%.*]] = function_ref @$s2sy9vBorrowNCyyAA3VNCV_SitF :
// CHECK-NEXT:    apply [[VBORROWNC]]([[MARK]], [[VOTHER_RESULT]])
// CHECK-NEXT:    destroy_value [[MARK]]
// CHECK-LABEL: } // end sil function '$s2sy14vOwnedNCBorrowyyF'
func vOwnedNCBorrow() { vBorrowNC(vMakeNC(), vOther()) }

// Borrowed yields.
// CHECK-LABEL: sil hidden [ossa] @$s2sy13vBorrowRValueyyAA6VStoreVF : $@convention(thin) (@guaranteed VStore) -> () {
// CHECK:       bb0([[ARG0:%.*]] : @guaranteed $VStore):
// CHECK:         [[BORROWK:%.*]] = function_ref @$s2sy6VStoreV7borrowKyAA6VKlassCXyyF :
// CHECK:         ([[BORROWK_YIELD:%.*]], [[BORROWK_TOKEN:%.*]], [[BORROWK_ALLOC:%.*]]) = begin_apply [[BORROWK]]([[ARG0]])
// CHECK:         [[COPY:%.*]] = copy_value [[BORROWK_YIELD]]
// CHECK:         end_apply [[BORROWK_TOKEN]]
// CHECK:         [[VUSEK:%.*]] = function_ref @$s2sy5vUseKyyAA6VKlassCF :
// CHECK:         [[VUSEK_RESULT:%.*]] = apply [[VUSEK]]([[COPY]])
// CHECK-LABEL: } // end sil function '$s2sy13vBorrowRValueyyAA6VStoreVF'
func vBorrowRValue(_ s: VStore) { vUseK(s.borrowK()) }

// CHECK-LABEL: sil hidden [ossa] @$s2sy10vBorrowArgyyAA6VStoreVF : $@convention(thin) (@guaranteed VStore) -> () {
// CHECK:       bb0([[ARG0:%.*]] : @guaranteed $VStore):
// CHECK:         [[BORROWK:%.*]] = function_ref @$s2sy6VStoreV7borrowKyAA6VKlassCXyyF :
// CHECK:         ([[BORROWK_YIELD:%.*]], [[BORROWK_TOKEN:%.*]], [[BORROWK_ALLOC:%.*]]) = begin_apply [[BORROWK]]([[ARG0]])
// CHECK:         [[COPY:%.*]] = copy_value [[BORROWK_YIELD]]
// CHECK:         end_apply [[BORROWK_TOKEN]]
// CHECK:         [[VOTHER:%.*]] = function_ref @$s2sy6vOtherSiyF :
// CHECK:         [[VOTHER_RESULT:%.*]] = apply [[VOTHER]]()
// CHECK:         [[VBORROWK:%.*]] = function_ref @$s2sy8vBorrowKyyAA6VKlassC_SitF :
// CHECK:         [[VBORROWK_RESULT:%.*]] = apply [[VBORROWK]]([[COPY]], [[VOTHER_RESULT]])
// CHECK-LABEL: } // end sil function '$s2sy10vBorrowArgyyAA6VStoreVF'
func vBorrowArg(_ s: VStore) { vBorrowK(s.borrowK(), vOther()) }

// A copyable borrowed yield used as a base is copied, as an r-value.
// CHECK-LABEL: sil hidden [ossa] @$s2sy13vBorrowMemberySiAA6VStoreVF : $@convention(thin) (@guaranteed VStore) -> Int {
// CHECK:       bb0([[ARG0:%.*]] : @guaranteed $VStore):
// CHECK:         [[BORROWPAIR:%.*]] = function_ref @$s2sy6VStoreV10borrowPairyAA5VPairVXyyF :
// CHECK-NEXT:    ([[BORROWPAIR_YIELD:%.*]], [[BORROWPAIR_TOKEN:%.*]], [[BORROWPAIR_ALLOC:%.*]]) = begin_apply [[BORROWPAIR]]([[ARG0]])
// CHECK-NEXT:    [[COPY:%.*]] = copy_value [[BORROWPAIR_YIELD]]
// CHECK-NEXT:    end_apply [[BORROWPAIR_TOKEN]] as $()
// CHECK-NEXT:    [[BORROW:%.*]] = begin_borrow [[COPY]]
// CHECK-NEXT:    [[N:%.*]] = struct_extract [[BORROW]], #VPair.n
// CHECK-NEXT:    end_borrow [[BORROW]]
// CHECK-NEXT:    destroy_value [[COPY]]
// CHECK-LABEL: } // end sil function '$s2sy13vBorrowMemberySiAA6VStoreVF'
func vBorrowMember(_ s: VStore) -> Int { s.borrowPair().n }

// CHECK-LABEL: sil hidden [ossa] @$s2sy12vBorrowNCArgyyAA8VNCStoreVF : $@convention(thin) (@guaranteed VNCStore) -> () {
// CHECK:       bb0([[ARG0:%.*]] : @guaranteed $VNCStore):
// CHECK:         [[COPY:%.*]] = copy_value [[ARG0]]
// CHECK:         [[VOTHER:%.*]] = function_ref @$s2sy6vOtherSiyF :
// CHECK:         [[VOTHER_RESULT:%.*]] = apply [[VOTHER]]()
// CHECK:         [[BORROWNC:%.*]] = function_ref @$s2sy8VNCStoreV8borrowNCyAA3VNCVXyyF :
// CHECK:         ([[BORROWNC_YIELD:%.*]], [[BORROWNC_TOKEN:%.*]], [[BORROWNC_ALLOC:%.*]]) = begin_apply [[BORROWNC]]({{%[0-9]+}})
// CHECK:         [[COPY2:%.*]] = copy_value [[BORROWNC_YIELD]]
// CHECK:         [[VBORROWNC:%.*]] = function_ref @$s2sy9vBorrowNCyyAA3VNCV_SitF :
// CHECK:         [[VBORROWNC_RESULT:%.*]] = apply [[VBORROWNC]]({{%[0-9]+}}, [[VOTHER_RESULT]])
// CHECK:         end_apply [[BORROWNC_TOKEN]]
// CHECK-LABEL: } // end sil function '$s2sy12vBorrowNCArgyyAA8VNCStoreVF'
func vBorrowNCArg(_ t: borrowing VNCStore) { vBorrowNC(t.borrowNC(), vOther()) }

// CHECK-LABEL: sil hidden [ossa] @$s2sy15vBorrowNCMemberySiAA8VNCStoreVF : $@convention(thin) (@guaranteed VNCStore) -> Int {
// CHECK:       bb0([[ARG0:%.*]] : @guaranteed $VNCStore):
// CHECK:         [[COPY:%.*]] = copy_value [[ARG0]]
// CHECK:         [[BORROWNC:%.*]] = function_ref @$s2sy8VNCStoreV8borrowNCyAA3VNCVXyyF :
// CHECK:         ([[BORROWNC_YIELD:%.*]], [[BORROWNC_TOKEN:%.*]], [[BORROWNC_ALLOC:%.*]]) = begin_apply [[BORROWNC]]({{%[0-9]+}})
// CHECK:         [[COPY2:%.*]] = copy_value [[BORROWNC_YIELD]]
// CHECK:         end_apply [[BORROWNC_TOKEN]]
// CHECK-LABEL: } // end sil function '$s2sy15vBorrowNCMemberySiAA8VNCStoreVF'
func vBorrowNCMember(_ t: borrowing VNCStore) -> Int { t.borrowNC().x }

// CHECK-LABEL: sil hidden [ossa] @$s2sy20vBorrowNCForceUnwrapyyAA8VNCStoreVF : $@convention(thin) (@guaranteed VNCStore) -> () {
// CHECK:       bb0([[ARG0:%.*]] : @guaranteed $VNCStore):
// CHECK:         [[VOTHER:%.*]] = function_ref @$s2sy6vOtherSiyF :
// CHECK-NEXT:    [[VOTHER_RESULT:%.*]] = apply [[VOTHER]]()
// CHECK-NEXT:    // function_ref VNCStore.borrowOptNC(_:)
// CHECK-NEXT:    [[BORROWOPTNC:%.*]] = function_ref @$s2sy8VNCStoreV11borrowOptNCyAA3VNCVSgXyyF :
// CHECK-NEXT:    ([[YIELD:%.*]], [[TOKEN:%.*]], [[ALLOC:%.*]]) = begin_apply [[BORROWOPTNC]]({{%[0-9]+}})
// CHECK-NEXT:    [[COPY:%.*]] = copy_value [[YIELD]]
// CHECK-NEXT:    [[MARK:%.*]] = mark_unresolved_non_copyable_value [no_consume_or_assign] [[COPY]]
// CHECK-NEXT:    [[BORROW:%.*]] = begin_borrow [[MARK]]
// CHECK-NEXT:    switch_enum [[BORROW]], case #Optional.some!enumelt: [[SOME:bb[0-9]+]], case #Optional.none!enumelt: {{bb[0-9]+}}
// CHECK:       [[SOME]]([[NC:%.*]] : @guaranteed $VNC):
// CHECK-NEXT:    // function_ref vBorrowNC(_:_:)
// CHECK-NEXT:    [[VBORROWNC:%.*]] = function_ref @$s2sy9vBorrowNCyyAA3VNCV_SitF :
// CHECK-NEXT:    apply [[VBORROWNC]]([[NC]], [[VOTHER_RESULT]])
// CHECK-NEXT:    end_borrow [[BORROW]]
// CHECK-NEXT:    destroy_value [[MARK]]
// CHECK-NEXT:    end_apply [[TOKEN]] as $()
// CHECK-NEXT:    dealloc_stack [[ALLOC]]
// CHECK-LABEL: } // end sil function '$s2sy20vBorrowNCForceUnwrapyyAA8VNCStoreVF'
func vBorrowNCForceUnwrap(_ t: borrowing VNCStore) { vBorrowNC(t.borrowOptNC()!, vOther()) }

// CHECK-LABEL: sil hidden [ossa] @$s2sy8VNCOuterV9forwardNCyAA3VNCVXyyF : $@yield_once_2 @convention(method) (@guaranteed VNCOuter) -> @yields @guaranteed VNC {
// CHECK:       bb0([[ARG0:%.*]] : @guaranteed $VNCOuter):
// CHECK:         [[BORROWNC:%.*]] = function_ref @$s2sy8VNCStoreV8borrowNCyAA3VNCVXyyF :
// CHECK-NEXT:    ([[YIELD:%.*]], [[TOKEN:%.*]], [[ALLOC:%.*]]) = begin_apply [[BORROWNC]]({{%[0-9]+}})
// CHECK-NEXT:    [[COPY:%.*]] = copy_value [[YIELD]]
// CHECK-NEXT:    [[MARK:%.*]] = mark_unresolved_non_copyable_value [no_consume_or_assign] [[COPY]]
// CHECK-NEXT:    [[BORROW:%.*]] = begin_borrow [[MARK]]
// CHECK-NEXT:    yield [[BORROW]], resume [[RESUME:bb[0-9]+]], unwind [[UNWIND:bb[0-9]+]]
// CHECK:       [[RESUME]]:
// CHECK-NEXT:    end_borrow [[BORROW]]
// CHECK-NEXT:    destroy_value [[MARK]]
// CHECK-NEXT:    end_apply [[TOKEN]] as $()
// CHECK:       [[UNWIND]]:
// CHECK-NEXT:    end_borrow [[BORROW]]
// CHECK-NEXT:    destroy_value [[MARK]]
// CHECK-NEXT:    end_apply [[TOKEN]] as $()
// CHECK-LABEL: } // end sil function '$s2sy8VNCOuterV9forwardNCyAA3VNCVXyyF'
struct VNCOuter: ~Copyable {
  var store = VNCStore()
  borrowing func forwardNC() -> yield borrow VNC { yield store.borrowNC() }
}

// CHECK-LABEL: sil hidden {{.*}}[ossa] @$s2sy14vBorrowNCForInyyAA8VNCArrayVF : $@convention(thin) (@guaranteed VNCArray) -> () {
// CHECK:       bb0([[ARG0:%.*]] : @guaranteed $VNCArray):
// CHECK:         [[BORROWELEMENTS:%.*]] = function_ref @$s2sy8VNCArrayV14borrowElementsys11InlineArrayVy$1_AA3VNCVGXyyF :
// CHECK-NEXT:    ([[YIELD:%.*]], [[TOKEN:%.*]], [[ALLOC:%.*]]) = begin_apply [[BORROWELEMENTS]]({{%[0-9]+}})
// CHECK-NEXT:    [[COPY:%.*]] = copy_value [[YIELD]]
// CHECK-NEXT:    [[MARK:%.*]] = mark_unresolved_non_copyable_value [no_consume_or_assign] [[COPY]]
// CHECK-NEXT:    [[BORROW:%.*]] = begin_borrow [[MARK]]
// CHECK-NEXT:    [[SEQUENCE:%.*]] = begin_borrow [var_decl] [[BORROW]]
// CHECK:         end_borrow [[SEQUENCE]]
// CHECK-NEXT:    end_borrow [[BORROW]]
// CHECK-NEXT:    destroy_value [[MARK]]
// CHECK-NEXT:    end_apply [[TOKEN]] as $()
// CHECK-LABEL: } // end sil function '$s2sy14vBorrowNCForInyyAA8VNCArrayVF'
@available(SwiftStdlib 6.4, *)
func vBorrowNCForIn(_ a: borrowing VNCArray) {
  for e in a.borrowElements() { vBorrowNC(e, vOther()) }
}

// Generic and noncopyable generic yields.
// CHECK-LABEL: sil hidden [ossa] @$s2sy8vGenericyyAA4VBoxVyxGz_xtlF : $@convention(thin) <T> (@inout VBox<T>, @in_guaranteed T) -> () {
// CHECK:       bb0([[ARG0:%.*]] : $*VBox<T>, [[ARG1:%.*]] : $*T):
// CHECK:         [[ACCESS:%.*]] = begin_access [read] [unknown] [[ARG0]]
// CHECK:         end_access [[ACCESS]]
// CHECK:         [[OWNEDT:%.*]] = function_ref @$s2sy4VBoxV6ownedTyxnXyyF :
// CHECK:         ([[OWNEDT_YIELD:%.*]], [[OWNEDT_TOKEN:%.*]], [[OWNEDT_ALLOC:%.*]]) = begin_apply [[OWNEDT]]<T>({{%[0-9]+}})
// CHECK:         end_apply [[OWNEDT_TOKEN]]
// CHECK:         [[VUSET:%.*]] = function_ref @$s2sy5vUseTyyxlF :
// CHECK:         [[VUSET_RESULT:%.*]] = apply [[VUSET]]<T>({{%[0-9]+}})
// CHECK:         [[ACCESS2:%.*]] = begin_access [read] [unknown] [[ARG0]]
// CHECK:         end_access [[ACCESS2]]
// CHECK:         [[BORROWT:%.*]] = function_ref @$s2sy4VBoxV7borrowTyxXyyF :
// CHECK:         ([[BORROWT_YIELD:%.*]], [[BORROWT_TOKEN:%.*]], [[BORROWT_ALLOC:%.*]]) = begin_apply [[BORROWT]]<T>({{%[0-9]+}})
// CHECK:         end_apply [[BORROWT_TOKEN]]
// CHECK:         [[VUSET2:%.*]] = function_ref @$s2sy5vUseTyyxlF :
// CHECK:         [[VUSET2_RESULT:%.*]] = apply [[VUSET2]]<T>({{%[0-9]+}})
// CHECK-LABEL: } // end sil function '$s2sy8vGenericyyAA4VBoxVyxGz_xtlF'
func vGeneric<T>(_ b: inout VBox<T>, _ t: T) {
  vUseT(b.ownedT())
  vUseT(b.borrowT())
}

// CHECK-LABEL: sil hidden [ossa] @$s2sy10vGenericNCyyAA6VNCBoxVyxGRi_zlF : $@convention(thin) <T where T : ~Copyable> (@in_guaranteed VNCBox<T>) -> () {
// CHECK:       bb0([[ARG0:%.*]] : $*VNCBox<T>):
// CHECK:         [[BORROWT:%.*]] = function_ref @$s2sy6VNCBoxVAARi_zrlE7borrowTyxXyyF :
// CHECK:         ([[BORROWT_YIELD:%.*]], [[BORROWT_TOKEN:%.*]], [[BORROWT_ALLOC:%.*]]) = begin_apply [[BORROWT]]<T>({{%[0-9]+}})
// CHECK:         [[VBORROWT:%.*]] = function_ref @$s2sy8vBorrowTyyxRi_zlF :
// CHECK:         [[VBORROWT_RESULT:%.*]] = apply [[VBORROWT]]<T>({{%[0-9]+}})
// CHECK:         end_apply [[BORROWT_TOKEN]]
// CHECK-LABEL: } // end sil function '$s2sy10vGenericNCyyAA6VNCBoxVyxGRi_zlF'
func vGenericNC<T: ~Copyable>(_ b: borrowing VNCBox<T>) { vBorrowT(b.borrowT()) }

// The owned yield of a generic T is @in. Also as the base of a member access,
// it is moved out of the coroutine before the coroutine resumes.
// CHECK-LABEL: sil hidden [ossa] @$s2sy19vOwnedGenericMemberySiAA4VBoxVyAA5VPairVGF :
// CHECK:         ([[YIELD:%.*]], [[TOKEN:%.*]], [[ALLOC:%.*]]) = begin_apply {{%.*}}<VPair>({{%.*}})
// CHECK-NEXT:    [[VALUE:%.*]] = load [take] [[YIELD]]
// CHECK-NEXT:    end_apply [[TOKEN]]
// CHECK-NEXT:    end_borrow
// CHECK-NEXT:    [[BORROW:%.*]] = begin_borrow [[VALUE]]
// CHECK-NEXT:    [[N:%.*]] = struct_extract [[BORROW]], #VPair.n
// CHECK-NEXT:    end_borrow [[BORROW]]
// CHECK-NEXT:    destroy_value [[VALUE]]
// CHECK-LABEL: } // end sil function '$s2sy19vOwnedGenericMemberySiAA4VBoxVyAA5VPairVGF'
func vOwnedGenericMember(_ b: VBox<VPair>) -> Int { b.ownedT().n }

// CHECK-LABEL: sil hidden [ossa] @$s2sy21vOwnedGenericMemberAOyxAA4VBoxVyADyxGGlF :
// CHECK:         ([[YIELD:%.*]], [[TOKEN:%.*]], [[ALLOC:%.*]]) = begin_apply {{%.*}}<VBox<T>>({{%.*}})
// CHECK-NEXT:    [[TEMP:%.*]] = alloc_stack $VBox<T>
// CHECK-NEXT:    copy_addr [take] [[YIELD]] to [init] [[TEMP]]
// CHECK-NEXT:    end_apply [[TOKEN]]
// CHECK-NEXT:    [[FIELD:%.*]] = struct_element_addr [[TEMP]], #VBox.t
// CHECK-NEXT:    copy_addr [[FIELD]] to [init] {{%.*}}
// CHECK-NEXT:    destroy_addr [[TEMP]]
// CHECK-LABEL: } // end sil function '$s2sy21vOwnedGenericMemberAOyxAA4VBoxVyADyxGGlF'
func vOwnedGenericMemberAO<T>(_ b: VBox<VBox<T>>) -> T { b.ownedT().t }

// A trivial value yielded at an address is loaded before the coroutine resumes.
// CHECK-LABEL: sil hidden [ossa] @$s2sy14vTrivialBorrowySiAA4VBoxVySiGF :
// CHECK:         ([[YIELD:%.*]], [[TOKEN:%.*]], [[ALLOC:%.*]]) = begin_apply {{%.*}}<Int>({{%.*}})
// CHECK-NEXT:    [[VALUE:%.*]] = load [trivial] [[YIELD]]
// CHECK-NEXT:    end_apply [[TOKEN]]
// CHECK-NEXT:    dealloc_stack [[ALLOC]]
// CHECK:         return [[VALUE]]
// CHECK-LABEL: } // end sil function '$s2sy14vTrivialBorrowySiAA4VBoxVySiGF'
func vTrivialBorrow(_ b: VBox<Int>) -> Int { b.borrowT() }

func vOwnedFn<T>(_ f: @escaping (T) -> T) -> yield (T) -> T { yield f }
func vBorrowFn<T>(_ f: @escaping (T) -> T) -> yield borrow (T) -> T { yield f }

// A yield is reabstracted to the substituted type before the coroutine resumes.
// CHECK-LABEL: sil hidden [ossa] @$s2sy16vReabstractOwnedySiycSiycF :
// CHECK:         ([[YIELD:%.*]], [[TOKEN:%.*]], [[ALLOC:%.*]]) = begin_apply {{%.*}}<() -> Int>({{%.*}})
// CHECK-NEXT:    [[VALUE:%.*]] = load [take] [[YIELD]]
// CHECK-NEXT:    [[CONV:%.*]] = convert_function [[VALUE]] to $@callee_guaranteed () -> @out Int
// CHECK-NEXT:    // function_ref
// CHECK-NEXT:    [[THUNK:%.*]] = function_ref @$sSiIegr_SiIegd_TR :
// CHECK-NEXT:    [[RESULT:%.*]] = partial_apply [callee_guaranteed] [[THUNK]]([[CONV]])
// CHECK-NEXT:    end_apply [[TOKEN]] as $()
// CHECK:         return [[RESULT]]
// CHECK-LABEL: } // end sil function '$s2sy16vReabstractOwnedySiycSiycF'
func vReabstractOwned(_ f: @escaping () -> Int) -> () -> Int { ownedGeneric(f) }

// CHECK-LABEL: sil hidden [ossa] @$s2sy17vReabstractBorrowySiycAA4VBoxVySiycGF :
// CHECK:         ([[YIELD:%.*]], [[TOKEN:%.*]], [[ALLOC:%.*]]) = begin_apply {{%.*}}<() -> Int>({{%.*}})
// CHECK-NEXT:    [[VALUE:%.*]] = load [copy] [[YIELD]]
// CHECK-NEXT:    [[CONV:%.*]] = convert_function [[VALUE]] to $@callee_guaranteed () -> @out Int
// CHECK-NEXT:    // function_ref
// CHECK-NEXT:    [[THUNK:%.*]] = function_ref @$sSiIegr_SiIegd_TR :
// CHECK-NEXT:    [[RESULT:%.*]] = partial_apply [callee_guaranteed] [[THUNK]]([[CONV]])
// CHECK-NEXT:    end_apply [[TOKEN]] as $()
// CHECK:         return [[RESULT]]
// CHECK-LABEL: } // end sil function '$s2sy17vReabstractBorrowySiycAA4VBoxVySiycGF'
func vReabstractBorrow(_ b: VBox<() -> Int>) -> () -> Int { b.borrowT() }

// CHECK-LABEL: sil hidden [ossa] @$s2sy18vReabstractOwnedFnyS2icS2icF :
// CHECK:         ([[YIELD:%.*]], [[TOKEN:%.*]], [[ALLOC:%.*]]) = begin_apply {{%.*}}<Int>({{%.*}})
// CHECK-NEXT:    [[CONV:%.*]] = convert_function [[YIELD]] to $@callee_guaranteed (@in_guaranteed Int) -> @out Int
// CHECK-NEXT:    // function_ref
// CHECK-NEXT:    [[THUNK:%.*]] = function_ref @$sS2iIegnr_S2iIegyd_TR :
// CHECK-NEXT:    [[RESULT:%.*]] = partial_apply [callee_guaranteed] [[THUNK]]([[CONV]])
// CHECK-NEXT:    end_apply [[TOKEN]] as $()
// CHECK:         return [[RESULT]]
// CHECK-LABEL: } // end sil function '$s2sy18vReabstractOwnedFnyS2icS2icF'
func vReabstractOwnedFn(_ f: @escaping (Int) -> Int) -> (Int) -> Int { vOwnedFn(f) }

// CHECK-LABEL: sil hidden [ossa] @$s2sy19vReabstractBorrowFnyS2icS2icF :
// CHECK:         ([[YIELD:%.*]], [[TOKEN:%.*]], [[ALLOC:%.*]]) = begin_apply {{%.*}}<Int>({{%.*}})
// CHECK-NEXT:    [[COPY:%.*]] = copy_value [[YIELD]]
// CHECK-NEXT:    [[CONV:%.*]] = convert_function [[COPY]] to $@callee_guaranteed (@in_guaranteed Int) -> @out Int
// CHECK-NEXT:    // function_ref
// CHECK-NEXT:    [[THUNK:%.*]] = function_ref @$sS2iIegnr_S2iIegyd_TR :
// CHECK-NEXT:    [[RESULT:%.*]] = partial_apply [callee_guaranteed] [[THUNK]]([[CONV]])
// CHECK-NEXT:    end_apply [[TOKEN]] as $()
// CHECK:         return [[RESULT]]
// CHECK-LABEL: } // end sil function '$s2sy19vReabstractBorrowFnyS2icS2icF'
func vReabstractBorrowFn(_ f: @escaping (Int) -> Int) -> (Int) -> Int { vBorrowFn(f) }

// Final class methods.
// CHECK-LABEL: sil hidden [ossa] @$s2sy11vFinalClassyyAA6VFinalCF : $@convention(thin) (@guaranteed VFinal) -> () {
// CHECK:       bb0([[ARG0:%.*]] : @guaranteed $VFinal):
// CHECK:         [[BORROWN:%.*]] = function_ref @$s2sy6VFinalC7borrowNySiXyyF :
// CHECK:         ([[BORROWN_YIELD:%.*]], [[BORROWN_TOKEN:%.*]], [[BORROWN_ALLOC:%.*]]) = begin_apply [[BORROWN]]([[ARG0]])
// CHECK:         end_apply [[BORROWN_TOKEN]]
// CHECK:         [[VUSET:%.*]] = function_ref @$s2sy5vUseTyyxlF :
// CHECK:         [[VUSET_RESULT:%.*]] = apply [[VUSET]]<Int>({{%[0-9]+}})
// CHECK-LABEL: } // end sil function '$s2sy11vFinalClassyyAA6VFinalCF'
func vFinalClass(_ c: VFinal) {
  vUseT(c.borrowN())
}

// Nesting at the call site.
// CHECK-LABEL: sil hidden [ossa] @$s2sy15vNestedBorrowNCyyAA8VNCStoreVF : $@convention(thin) (@guaranteed VNCStore) -> () {
// CHECK:       bb0([[ARG0:%.*]] : @guaranteed $VNCStore):
// CHECK:         [[COPY:%.*]] = copy_value [[ARG0]]
// CHECK:         [[VOTHER:%.*]] = function_ref @$s2sy6vOtherSiyF :
// CHECK:         [[VOTHER_RESULT:%.*]] = apply [[VOTHER]]()
// CHECK:         [[BORROWNC:%.*]] = function_ref @$s2sy8VNCStoreV8borrowNCyAA3VNCVXyyF :
// CHECK:         ([[BORROWNC_YIELD:%.*]], [[BORROWNC_TOKEN:%.*]], [[BORROWNC_ALLOC:%.*]]) = begin_apply [[BORROWNC]]({{%[0-9]+}})
// CHECK:         [[COPY2:%.*]] = copy_value [[BORROWNC_YIELD]]
// CHECK:         [[VPASSBORROWNC:%.*]] = function_ref @$s2sy13vPassBorrowNCyyAA3VNCVXyADF :
// CHECK:         ([[VPASSBORROWNC_YIELD:%.*]], [[VPASSBORROWNC_TOKEN:%.*]], [[VPASSBORROWNC_ALLOC:%.*]]) = begin_apply [[VPASSBORROWNC]]({{%[0-9]+}})
// CHECK:         [[COPY3:%.*]] = copy_value [[VPASSBORROWNC_YIELD]]
// CHECK:         [[VBORROWNC:%.*]] = function_ref @$s2sy9vBorrowNCyyAA3VNCV_SitF :
// CHECK:         [[VBORROWNC_RESULT:%.*]] = apply [[VBORROWNC]]({{%[0-9]+}}, [[VOTHER_RESULT]])
// CHECK:         end_apply [[VPASSBORROWNC_TOKEN]]
// CHECK:         end_apply [[BORROWNC_TOKEN]]
// CHECK-LABEL: } // end sil function '$s2sy15vNestedBorrowNCyyAA8VNCStoreVF'
func vNestedBorrowNC(_ t: borrowing VNCStore) { vBorrowNC(vPassBorrowNC(t.borrowNC()), vOther()) }

// A consumed noncopyable argument's access also begins with the call.
// CHECK-LABEL: sil hidden [ossa] @$s2sy14vNestedConsumeyyF : $@convention(thin) () -> () {
// CHECK:       bb0:
// CHECK:         [[INIT:%.*]] = function_ref @$s2sy7VNCPairVACycfC :
// CHECK:         [[INIT_RESULT:%.*]] = apply [[INIT]]({{%[0-9]+}})
// CHECK:         [[VOTHER:%.*]] = function_ref @$s2sy6vOtherSiyF :
// CHECK:         [[VOTHER_RESULT:%.*]] = apply [[VOTHER]]()
// CHECK:         [[ACCESS:%.*]] = begin_access [deinit] [unknown] {{%[0-9]+}}
// CHECK:         [[LOAD_TAKE:%.*]] = load [take] {{%[0-9]+}}
// CHECK:         [[VPASSCONSUMENC:%.*]] = function_ref @$s2sy14vPassConsumeNCyyAA3VNCVnXyADn_SitF :
// CHECK:         ([[VPASSCONSUMENC_YIELD:%.*]], [[VPASSCONSUMENC_TOKEN:%.*]], [[VPASSCONSUMENC_ALLOC:%.*]]) = begin_apply [[VPASSCONSUMENC]]([[LOAD_TAKE]], [[VOTHER_RESULT]])
// CHECK:         end_apply [[VPASSCONSUMENC_TOKEN]]
// CHECK:         end_access [[ACCESS]]
// CHECK:         [[VCONSUMENC:%.*]] = function_ref @$s2sy10vConsumeNCyyAA3VNCVnF :
// CHECK:         [[VCONSUMENC_RESULT:%.*]] = apply [[VCONSUMENC]]({{%[0-9]+}})
// CHECK-LABEL: } // end sil function '$s2sy14vNestedConsumeyyF'
func vNestedConsume() {
  var p = VNCPair()
  vConsumeNC(vPassConsumeNC(p.a, vOther()))
  p = VNCPair()
  _ = p
}

// Nesting in the callee: yield another single-yield function's yield.
// CHECK-LABEL: sil hidden [ossa] @$s2sy16vYieldBorrowNCOfyyAA3VNCVXyAA8VNCStoreVF : $@yield_once_2 @convention(thin) (@guaranteed VNCStore) -> @yields @guaranteed VNC {
// CHECK:       bb0([[ARG0:%.*]] : @guaranteed $VNCStore):
// CHECK:         [[COPY:%.*]] = copy_value [[ARG0]]
// CHECK:         [[BORROWNC:%.*]] = function_ref @$s2sy8VNCStoreV8borrowNCyAA3VNCVXyyF :
// CHECK:         ([[BORROWNC_YIELD:%.*]], [[BORROWNC_TOKEN:%.*]], [[BORROWNC_ALLOC:%.*]]) = begin_apply [[BORROWNC]]({{%[0-9]+}})
// CHECK:         [[COPY2:%.*]] = copy_value [[BORROWNC_YIELD]]
// CHECK:         yield {{%[0-9]+}}, resume bb1, unwind bb2
// CHECK:       bb1:
// CHECK:         end_apply [[BORROWNC_TOKEN]]
// CHECK:       bb2:
// CHECK:         end_apply [[BORROWNC_TOKEN]]
// CHECK-LABEL: } // end sil function '$s2sy16vYieldBorrowNCOfyyAA3VNCVXyAA8VNCStoreVF'
func vYieldBorrowNCOf(_ t: borrowing VNCStore) -> yield borrow VNC { yield t.borrowNC() }

// CHECK-LABEL: sil hidden [ossa] @$s2sy13vYieldOwnedOfyyAA6VKlassCnXyAA6VStoreVF : $@yield_once_2 @convention(thin) (@guaranteed VStore) -> @yields @owned VKlass {
// CHECK:       bb0([[ARG0:%.*]] : @guaranteed $VStore):
// CHECK:         [[OWNEDK:%.*]] = function_ref @$s2sy6VStoreV6ownedKyAA6VKlassCnXyyF :
// CHECK:         ([[OWNEDK_YIELD:%.*]], [[OWNEDK_TOKEN:%.*]], [[OWNEDK_ALLOC:%.*]]) = begin_apply [[OWNEDK]]([[ARG0]])
// CHECK:         end_apply [[OWNEDK_TOKEN]]
// CHECK:         yield [[OWNEDK_YIELD]], resume bb1, unwind bb2
// CHECK:       bb1:
// CHECK:       bb2:
// CHECK-LABEL: } // end sil function '$s2sy13vYieldOwnedOfyyAA6VKlassCnXyAA6VStoreVF'
func vYieldOwnedOf(_ s: VStore) -> yield VKlass { yield s.ownedK() }

// Temporaries.
// CHECK-LABEL: sil hidden [ossa] @$s2sy9vTempBaseyyF : $@convention(thin) () -> () {
// CHECK:       bb0:
// CHECK:         [[VMAKESTORE:%.*]] = function_ref @$s2sy10vMakeStoreAA6VStoreVyF :
// CHECK:         [[VMAKESTORE_RESULT:%.*]] = apply [[VMAKESTORE]]()
// CHECK:         [[BORROWK:%.*]] = function_ref @$s2sy6VStoreV7borrowKyAA6VKlassCXyyF :
// CHECK:         ([[BORROWK_YIELD:%.*]], [[BORROWK_TOKEN:%.*]], [[BORROWK_ALLOC:%.*]]) = begin_apply [[BORROWK]]({{%[0-9]+}})
// CHECK:         [[COPY:%.*]] = copy_value [[BORROWK_YIELD]]
// CHECK:         end_apply [[BORROWK_TOKEN]]
// CHECK:         [[VUSEK:%.*]] = function_ref @$s2sy5vUseKyyAA6VKlassCF :
// CHECK:         [[VUSEK_RESULT:%.*]] = apply [[VUSEK]]([[COPY]])
// CHECK-LABEL: } // end sil function '$s2sy9vTempBaseyyF'
func vTempBase() { vUseK(vMakeStore().borrowK()) }

// CHECK-LABEL: sil hidden [ossa] @$s2sy8vTempArgyyF : $@convention(thin) () -> () {
// CHECK:       bb0:
// CHECK:         [[VMAKENCVALUE:%.*]] = function_ref @$s2sy12vMakeNCValueAA3VNCVyF :
// CHECK:         [[VMAKENCVALUE_RESULT:%.*]] = apply [[VMAKENCVALUE]]()
// CHECK:         [[VOTHER:%.*]] = function_ref @$s2sy6vOtherSiyF :
// CHECK:         [[VOTHER_RESULT:%.*]] = apply [[VOTHER]]()
// CHECK:         [[VPASSBORROWNC:%.*]] = function_ref @$s2sy13vPassBorrowNCyyAA3VNCVXyADF :
// CHECK:         ([[VPASSBORROWNC_YIELD:%.*]], [[VPASSBORROWNC_TOKEN:%.*]], [[VPASSBORROWNC_ALLOC:%.*]]) = begin_apply [[VPASSBORROWNC]]({{%[0-9]+}})
// CHECK:         [[COPY:%.*]] = copy_value [[VPASSBORROWNC_YIELD]]
// CHECK:         [[VBORROWNC:%.*]] = function_ref @$s2sy9vBorrowNCyyAA3VNCV_SitF :
// CHECK:         [[VBORROWNC_RESULT:%.*]] = apply [[VBORROWNC]]({{%[0-9]+}}, [[VOTHER_RESULT]])
// CHECK:         end_apply [[VPASSBORROWNC_TOKEN]]
// CHECK-LABEL: } // end sil function '$s2sy8vTempArgyyF'
func vTempArg() { vBorrowNC(vPassBorrowNC(vMakeNCValue()), vOther()) }

// CHECK-LABEL: sil hidden [ossa] @$s2sy10vYieldTempyAA6VKlassCXyyF : $@yield_once_2 @convention(thin) () -> @yields @guaranteed VKlass {
// CHECK:       bb0:
// CHECK:         [[VMAKEK:%.*]] = function_ref @$s2sy6vMakeKAA6VKlassCyF :
// CHECK:         [[VMAKEK_RESULT:%.*]] = apply [[VMAKEK]]()
// CHECK:         yield [[VMAKEK_RESULT]], resume bb1, unwind bb2
// CHECK:       bb1:
// CHECK:       bb2:
// CHECK-LABEL: } // end sil function '$s2sy10vYieldTempyAA6VKlassCXyyF'
func vYieldTemp() -> yield borrow VKlass { yield vMakeK() }

struct Failure: Error {}

extension Counter {
  // A throwing single-yield function throws only before it yields.
  // CHECK-LABEL: sil hidden [ossa] @$s2sy7CounterV20throwingBorrowedTextyySSXySbKF : $@yield_once_2 @convention(method) (Bool, @guaranteed Counter) -> (@yields @guaranteed String, @error any Error) {
  // CHECK:         cond_br {{%.*}}, [[THROW:bb[0-9]+]], [[YIELD:bb[0-9]+]]
  // CHECK:       [[THROW]]:
  // CHECK:         throw
  // CHECK:       [[YIELD]]:
  // CHECK-NEXT:    [[TEXT:%.*]] = struct_extract {{%.*}}, #Counter.text
  // CHECK-NEXT:    yield [[TEXT]], resume
  // CHECK-LABEL: } // end sil function '$s2sy7CounterV20throwingBorrowedTextyySSXySbKF'
  func throwingBorrowedText(_ fail: Bool) throws -> yield borrow String {
    if fail {
      throw Failure()
    }
    yield text
  }
}

// A call to a throwing single-yield function is a try_begin_apply. Its error
// edge has no coroutine to end.
// CHECK-LABEL: sil hidden [ossa] @$s2sy16testThrowingCallyyAA7CounterVKF : $@convention(thin) (@guaranteed Counter) -> @error any Error {
// CHECK:         [[FN:%.*]] = function_ref @$s2sy7CounterV20throwingBorrowedTextyySSXySbKF
// CHECK-NEXT:    try_begin_apply [[FN]]({{%.*}}, {{%.*}}) : {{.*}}, normal [[NORMAL:bb[0-9]+]], error [[ERROR:bb[0-9]+]]
// CHECK:       [[NORMAL]]([[TEXT:%.*]] : @guaranteed $String, [[TOKEN:%.*]] : @guaranteed $Builtin.SILToken, [[ALLOC:%.*]] : $*Builtin.SILToken):
// CHECK-NEXT:    [[COPY:%.*]] = copy_value [[TEXT]]
// CHECK-NEXT:    end_apply [[TOKEN]] as $()
// CHECK-NEXT:    // function_ref
// CHECK-NEXT:    [[USE:%.*]] = function_ref @$s2sy9useStringyySSF
// CHECK-NEXT:    apply [[USE]]([[COPY]])
// CHECK-NEXT:    destroy_value [[COPY]]
// CHECK-NEXT:    dealloc_stack [[ALLOC]]
// CHECK:       [[ERROR]]([[E:%.*]] : @owned $any Error):
// CHECK-NEXT:    end_formal_scope
// CHECK-NEXT:    throw [[E]]
// CHECK-LABEL: } // end sil function '$s2sy16testThrowingCallyyAA7CounterVKF'
func testThrowingCall(_ c: Counter) throws {
  useString(try c.throwingBorrowedText(false))
}

func rethrowingText(_ body: () throws -> String) rethrows -> yield String {
  yield try body()
}

// A call that doesn't rethrow is a nothrow begin_apply.
// CHECK-LABEL: sil hidden [ossa] @$s2sy29testRethrowingNonthrowingCallSSyF : $@convention(thin) () -> @owned String {
// CHECK:         [[FN:%.*]] = function_ref @$s2sy14rethrowingTextyySSnXySSyKXEKF
// CHECK-NEXT:    ([[TEXT:%.*]], [[TOKEN:%.*]], [[ALLOC:%.*]]) = begin_apply [nothrow] [[FN]]({{%.*}})
// CHECK-NEXT:    end_apply [[TOKEN]] as $()
// CHECK-NEXT:    dealloc_stack [[ALLOC]]
// CHECK-NEXT:    return [[TEXT]]
// CHECK-LABEL: } // end sil function '$s2sy29testRethrowingNonthrowingCallSSyF'
func testRethrowingNonthrowingCall() -> String {
  rethrowingText { "" }
}

// CHECK-LABEL: sil hidden [ossa] @$s2sy26testRethrowingThrowingCallSSyKF : $@convention(thin) () -> (@owned String, @error any Error) {
// CHECK:         [[FN:%.*]] = function_ref @$s2sy14rethrowingTextyySSnXySSyKXEKF
// CHECK-NEXT:    try_begin_apply [[FN]]({{%.*}}) : {{.*}}, normal [[NORMAL:bb[0-9]+]], error [[ERROR:bb[0-9]+]]
// CHECK:       [[NORMAL]]([[TEXT:%.*]] : @owned $String, [[TOKEN:%.*]] : @guaranteed $Builtin.SILToken, [[ALLOC:%.*]] : $*Builtin.SILToken):
// CHECK-NEXT:    end_apply [[TOKEN]] as $()
// CHECK-NEXT:    dealloc_stack [[ALLOC]]
// CHECK-NEXT:    return [[TEXT]]
// CHECK:       [[ERROR]]([[E:%.*]] : @owned $any Error):
// CHECK-NEXT:    throw [[E]]
// CHECK-LABEL: } // end sil function '$s2sy26testRethrowingThrowingCallSSyKF'
func testRethrowingThrowingCall() throws -> String {
  try rethrowingText { throw Failure() }
}
