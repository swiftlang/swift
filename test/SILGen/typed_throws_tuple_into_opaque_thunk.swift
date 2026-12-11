// RUN: %target-swift-emit-silgen-ossa -o /dev/null -enable-sil-opaque-values %s

// RUN: %target-swift-emit-silgen %s | %FileCheck %s
// RUN: %target-swift-emit-sil %s -sil-verify-all > /dev/null

// https://github.com/swiftlang/swift/issues/77880
// (and related: https://github.com/swiftlang/swift/issues/88027)
//
// Passing a `(T) throws(E) -> R` closure literal, where `R` is a tuple
// (possibly `Void`), to a parameter of type `(T) throws -> U` for a
// generic `U`. The literal is emitted directly at the parameter's
// abstraction, with an `@out` tuple result and its typed error erased
// to `any Error`, so no reabstraction thunk is needed. A function value
// of the same type instead goes through an error-erasing thunk followed
// by a thunk that reabstracts the tuple result into `@out U`.

enum E: Error { case foo }

struct Holder {
  // Three distinct entry points, differing only in the parameter's throws
  // convention.

  mutating func rethrowsBytes<T>(_ body: (UnsafeMutableRawPointer) throws -> T) rethrows -> T {
    fatalError()
  }
  mutating func throwsBytes<T>(_ body: (UnsafeMutableRawPointer) throws -> T) throws -> T {
    fatalError()
  }
  mutating func throwsAnyBytes<T>(_ body: (UnsafeMutableRawPointer) throws(any Error) -> T) throws(any Error) -> T {
    fatalError()
  }
}

// ----------------------------------------------------------------------------
// Case 1: empty tuple (Void) via `rethrows`.
// ----------------------------------------------------------------------------

// CHECK-LABEL: sil hidden [ossa] @$s36typed_throws_tuple_into_opaque_thunk12compilesVoidyyKF
// CHECK:         [[FN:%.*]] = function_ref @$s36typed_throws_tuple_into_opaque_thunk12compilesVoidyyKFySvAA1EOYKXEfU_ : $@convention(thin) @substituted <τ_0_0> (UnsafeMutableRawPointer) -> (@out τ_0_0, @error any Error) for <()>
// CHECK-NEXT:    [[THICK:%.*]] = thin_to_thick_function [[FN]]
// CHECK:         try_apply {{%.*}}<()>({{%.*}}, [[THICK]], {{%.*}})
// CHECK:       } // end sil function '$s36typed_throws_tuple_into_opaque_thunk12compilesVoidyyKF'
// CHECK-LABEL: sil private [closure] [ossa] @$s36typed_throws_tuple_into_opaque_thunk12compilesVoidyyKFySvAA1EOYKXEfU_ : $@convention(thin) @substituted <τ_0_0> (UnsafeMutableRawPointer) -> (@out τ_0_0, @error any Error) for <()> {
// CHECK:       bb0({{%.*}} : $*(), {{%.*}} : $UnsafeMutableRawPointer):
func compilesVoid() throws {
  var h = Holder()
  try h.rethrowsBytes { (p) throws(E) in
  }
}

// ----------------------------------------------------------------------------
// Case 2: trivial 2-tuple via `rethrows`.
// ----------------------------------------------------------------------------

// CHECK-LABEL: sil hidden [ossa] @$s36typed_throws_tuple_into_opaque_thunk14compilesPairOfSi_SitSgyKF
// CHECK:         [[FN:%.*]] = function_ref @$s36typed_throws_tuple_into_opaque_thunk14compilesPairOfSi_SitSgyKFSi_SitSvAA1EOYKXEfU_ : $@convention(thin) @substituted <τ_0_0> (UnsafeMutableRawPointer) -> (@out τ_0_0, @error any Error) for <(Int, Int)>
// CHECK-NEXT:    [[THICK:%.*]] = thin_to_thick_function [[FN]]
// CHECK:         try_apply {{%.*}}<(Int, Int)>({{%.*}}, [[THICK]], {{%.*}})
// CHECK:       } // end sil function '$s36typed_throws_tuple_into_opaque_thunk14compilesPairOfSi_SitSgyKF'
// CHECK-LABEL: sil private [closure] [ossa] @$s36typed_throws_tuple_into_opaque_thunk14compilesPairOfSi_SitSgyKFSi_SitSvAA1EOYKXEfU_ : $@convention(thin) @substituted <τ_0_0> (UnsafeMutableRawPointer) -> (@out τ_0_0, @error any Error) for <(Int, Int)> {
// CHECK:       bb0([[OUT:%.*]] : $*(Int, Int), {{%.*}} : $UnsafeMutableRawPointer):
// CHECK:         tuple_element_addr [[OUT]], 0
// CHECK-NEXT:    tuple_element_addr [[OUT]], 1
func compilesPairOf() throws -> (Int, Int)? {
  var h = Holder()
  return try h.rethrowsBytes { (p) throws(E) -> (Int, Int) in
    return (1, 2)
  }
}

// ----------------------------------------------------------------------------
// Case 3: heterogeneous 3-tuple containing a reference-counted element
// (`String`) via `throws`.
// ----------------------------------------------------------------------------

// CHECK-LABEL: sil hidden [ossa] @$s36typed_throws_tuple_into_opaque_thunk14compilesTripleSi_SSSbtSgyKF
// CHECK:         [[FN:%.*]] = function_ref @$s36typed_throws_tuple_into_opaque_thunk14compilesTripleSi_SSSbtSgyKFSi_SSSbtSvAA1EOYKXEfU_ : $@convention(thin) @substituted <τ_0_0> (UnsafeMutableRawPointer) -> (@out τ_0_0, @error any Error) for <(Int, String, Bool)>
// CHECK-NEXT:    [[THICK:%.*]] = thin_to_thick_function [[FN]]
// CHECK:         try_apply {{%.*}}<(Int, String, Bool)>({{%.*}}, [[THICK]], {{%.*}})
// CHECK:       } // end sil function '$s36typed_throws_tuple_into_opaque_thunk14compilesTripleSi_SSSbtSgyKF'
// CHECK-LABEL: sil private [closure] [ossa] @$s36typed_throws_tuple_into_opaque_thunk14compilesTripleSi_SSSbtSgyKFSi_SSSbtSvAA1EOYKXEfU_ : $@convention(thin) @substituted <τ_0_0> (UnsafeMutableRawPointer) -> (@out τ_0_0, @error any Error) for <(Int, String, Bool)> {
// CHECK:       bb0([[OUT:%.*]] : $*(Int, String, Bool), {{%.*}} : $UnsafeMutableRawPointer):
// CHECK:         [[STR:%.*]] = tuple_element_addr [[OUT]], 1
// CHECK:         store {{%.*}} to [init] [[STR]]
func compilesTriple() throws -> (Int, String, Bool)? {
  var h = Holder()
  return try h.throwsBytes { (p) throws(E) -> (Int, String, Bool) in
    return (42, "hi", true)
  }
}

// ----------------------------------------------------------------------------
// Case 4: `throws(any Error)` on the parameter, which lowers the same as
// untyped `throws`.
// ----------------------------------------------------------------------------

// CHECK-LABEL: sil hidden [ossa] @$s36typed_throws_tuple_into_opaque_thunk20compilesThrowsAnyAllSi_SitSgyKF
// CHECK:         [[FN:%.*]] = function_ref @$s36typed_throws_tuple_into_opaque_thunk20compilesThrowsAnyAllSi_SitSgyKFSi_SitSvAA1EOYKXEfU_ : $@convention(thin) @substituted <τ_0_0> (UnsafeMutableRawPointer) -> (@out τ_0_0, @error any Error) for <(Int, Int)>
// CHECK-NEXT:    [[THICK:%.*]] = thin_to_thick_function [[FN]]
// CHECK:         try_apply {{%.*}}<(Int, Int)>({{%.*}}, [[THICK]], {{%.*}})
// CHECK:       } // end sil function '$s36typed_throws_tuple_into_opaque_thunk20compilesThrowsAnyAllSi_SitSgyKF'
func compilesThrowsAnyAll() throws -> (Int, Int)? {
  var h = Holder()
  return try h.throwsAnyBytes { (p) throws(E) -> (Int, Int) in
    return (3, 4)
  }
}

// ----------------------------------------------------------------------------
// Function values: the typed error is erased by one thunk, and the tuple
// result is reabstracted into `@out` by a second.
// ----------------------------------------------------------------------------

// CHECK-LABEL: sil hidden [ossa] @$s36typed_throws_tuple_into_opaque_thunk12forwardsVoidyyySvAA1EOYKXEKF
// CHECK:         function_ref @$sSv36typed_throws_tuple_into_opaque_thunk1EOIgyzo_Svs5Error_pIegyzo_TR
// CHECK:         function_ref @$sSvs5Error_pIgyzo_SvytsAA_pIegyrzo_TR
// CHECK:       } // end sil function '$s36typed_throws_tuple_into_opaque_thunk12forwardsVoidyyySvAA1EOYKXEKF'
func forwardsVoid(_ fn: (UnsafeMutableRawPointer) throws(E) -> ()) throws {
  var h = Holder()
  try h.rethrowsBytes(fn)
}

// CHECK-LABEL: sil shared [transparent] [serialized] [reabstraction_thunk] [ossa] @$sSv36typed_throws_tuple_into_opaque_thunk1EOIgyzo_Svs5Error_pIegyzo_TR : $@convention(thin) (UnsafeMutableRawPointer, @guaranteed @noescape @callee_guaranteed (UnsafeMutableRawPointer) -> @error E) -> @error any Error {
// CHECK:       bb{{[0-9]+}}([[ERR:%.*]] : $E):
// CHECK:         alloc_existential_box $any Error, $E
// CHECK:         throw

// CHECK-LABEL: sil shared [transparent] [serialized] [reabstraction_thunk] [ossa] @$sSvs5Error_pIgyzo_SvytsAA_pIegyrzo_TR : $@convention(thin) (UnsafeMutableRawPointer, @guaranteed @noescape @callee_guaranteed (UnsafeMutableRawPointer) -> @error any Error) -> (@out (), @error any Error) {
// CHECK:       bb0({{%.*}} : $*(), [[PTR:%.*]] : $UnsafeMutableRawPointer, [[INNER:%.*]] : @guaranteed $@noescape @callee_guaranteed (UnsafeMutableRawPointer) -> @error any Error):
// CHECK-NEXT:    try_apply [[INNER]]([[PTR]])

// CHECK-LABEL: sil hidden [ossa] @$s36typed_throws_tuple_into_opaque_thunk12forwardsPairySi_SitSi_SitSvAA1EOYKXEKF
// CHECK:         function_ref @$sSvS2i36typed_throws_tuple_into_opaque_thunk1EOIgyddzo_SvS2is5Error_pIegyddzo_TR
// CHECK:         function_ref @$sSvS2is5Error_pIgyddzo_SvSi_SitsAA_pIegyrzo_TR
// CHECK:       } // end sil function '$s36typed_throws_tuple_into_opaque_thunk12forwardsPairySi_SitSi_SitSvAA1EOYKXEKF'
func forwardsPair(_ fn: (UnsafeMutableRawPointer) throws(E) -> (Int, Int)) throws -> (Int, Int) {
  var h = Holder()
  return try h.rethrowsBytes(fn)
}

// CHECK-LABEL: sil shared [transparent] [serialized] [reabstraction_thunk] [ossa] @$sSvS2is5Error_pIgyddzo_SvSi_SitsAA_pIegyrzo_TR : $@convention(thin) (UnsafeMutableRawPointer, @guaranteed @noescape @callee_guaranteed (UnsafeMutableRawPointer) -> (Int, Int, @error any Error)) -> (@out (Int, Int), @error any Error) {
// CHECK:       bb0([[OUT:%.*]] : $*(Int, Int), [[PTR:%.*]] : $UnsafeMutableRawPointer, [[INNER:%.*]] : @guaranteed
// CHECK-NEXT:    [[OUT0:%.*]] = tuple_element_addr [[OUT]], 0
// CHECK-NEXT:    [[OUT1:%.*]] = tuple_element_addr [[OUT]], 1
// CHECK-NEXT:    try_apply [[INNER]]([[PTR]]) {{.*}} normal [[NORMAL:bb[0-9]+]], error
// CHECK:       [[NORMAL]]([[RES:%.*]] : $(Int, Int)):
// CHECK-NEXT:    ([[E0:%.*]], [[E1:%.*]]) = destructure_tuple [[RES]]
// CHECK-NEXT:    store [[E0]] to [trivial] [[OUT0]]
// CHECK-NEXT:    store [[E1]] to [trivial] [[OUT1]]

// CHECK-LABEL: sil hidden [ossa] @$s36typed_throws_tuple_into_opaque_thunk14forwardsTripleySi_SSSbtSi_SSSbtSvAA1EOYKXEKF
// CHECK:         function_ref @$sSvSiSSSb36typed_throws_tuple_into_opaque_thunk1EOIgydodzo_SvSiSSSbs5Error_pIegydodzo_TR
// CHECK:         function_ref @$sSvSiSSSbs5Error_pIgydodzo_SvSi_SSSbtsAA_pIegyrzo_TR
// CHECK:       } // end sil function '$s36typed_throws_tuple_into_opaque_thunk14forwardsTripleySi_SSSbtSi_SSSbtSvAA1EOYKXEKF'
func forwardsTriple(_ fn: (UnsafeMutableRawPointer) throws(E) -> (Int, String, Bool)) throws -> (Int, String, Bool) {
  var h = Holder()
  return try h.throwsBytes(fn)
}

// CHECK-LABEL: sil shared [transparent] [serialized] [reabstraction_thunk] [ossa] @$sSvSiSSSbs5Error_pIgydodzo_SvSi_SSSbtsAA_pIegyrzo_TR : $@convention(thin) (UnsafeMutableRawPointer, @guaranteed @noescape @callee_guaranteed (UnsafeMutableRawPointer) -> (Int, @owned String, Bool, @error any Error)) -> (@out (Int, String, Bool), @error any Error) {
// CHECK:       bb0([[OUT:%.*]] : $*(Int, String, Bool), [[PTR:%.*]] : $UnsafeMutableRawPointer, [[INNER:%.*]] : @guaranteed
// CHECK-NEXT:    [[OUT0:%.*]] = tuple_element_addr [[OUT]], 0
// CHECK-NEXT:    [[OUT1:%.*]] = tuple_element_addr [[OUT]], 1
// CHECK-NEXT:    [[OUT2:%.*]] = tuple_element_addr [[OUT]], 2
// CHECK-NEXT:    try_apply [[INNER]]([[PTR]]) {{.*}} normal [[NORMAL:bb[0-9]+]], error
// CHECK:       [[NORMAL]]([[RES:%.*]] : @owned $(Int, String, Bool)):
// CHECK-NEXT:    ([[E0:%.*]], [[E1:%.*]], [[E2:%.*]]) = destructure_tuple [[RES]]
// CHECK-NEXT:    store [[E0]] to [trivial] [[OUT0]]
// CHECK-NEXT:    store [[E1]] to [init] [[OUT1]]
// CHECK-NEXT:    store [[E2]] to [trivial] [[OUT2]]

// Sibling: outer pattern is a tuple `(opaque T, String?)` whose first
// element substitutes to `()`. The fix's interface-type gate prevents
// the whole-tuple-into-opaque branch from mis-claiming the sibling
// `String?` slot when recursively processing the empty-tuple element.

protocol DonutFryer {}

extension DonutFryer {
  @discardableResult
  func fry<T>(perform: () throws -> (donut: T, glaze: String?)) rethrows -> T {
    let (d, _) = try perform()
    return d
  }
}

func drainOil() {}

struct DonutShop {
  let fryer: DonutFryer
  func openForBusiness(_ fn: () -> (donut: (), glaze: String?)) {
    self.fryer.fry(perform: fn)
  }
}

// CHECK-LABEL: sil shared {{.*}}[reabstraction_thunk] {{.*}}@$sSSSgs5Error_pIgozo_ytAAsAB_pIegrozo_TR
// CHECK: bb0([[OUT:%.*]] : $*(), [[INNER:%.*]] : @guaranteed $@noescape @callee_guaranteed () -> (@owned Optional<String>, @error any Error)):
// CHECK-NEXT: try_apply [[INNER]]()

