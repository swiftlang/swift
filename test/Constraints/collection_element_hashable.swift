// RUN: %target-swift-emit-silgen -module-name main -swift-version 5 %s | %FileCheck %s

// The constraint solver must not form Set<T> or Dictionary<T, V> when T does
// not conform to Hashable. It formed types such as Set<Any> and [Base: Int],
// and SILGen aborted on the invalid conformance in the substitution map of
// _setUpCast() or _dictionaryUpCast().

func takeAny(_: [Any]) {}
func takeDescriptions(_: [any CustomStringConvertible]) {}
func takeBase(_: [Base]) {}

class Base {}

final class Derived: Base, Hashable {
  static func == (lhs: Derived, rhs: Derived) -> Bool { lhs === rhs }
  func hash(into hasher: inout Hasher) {}
}

final class Other: Base, Hashable {
  static func == (lhs: Other, rhs: Other) -> Bool { lhs === rhs }
  func hash(into hasher: inout Hasher) {}
}

// The element type binding of the generic argument of Array.init(_:).

// CHECK-LABEL: sil hidden [ossa] @$s4main9toAnyListyyShySSGF :
// CHECK-NOT: _setUpCast
// CHECK: apply {{%[0-9]+}}<String, Set<String>>(
// CHECK: function_ref @$ss15_arrayForceCastySayq_GSayxGr0_lF
// CHECK: apply {{%[0-9]+}}<String, Any>(
// CHECK-NOT: _setUpCast
// CHECK: } // end sil function '$s4main9toAnyListyyShySSGF'
func toAnyList(_ s: Set<String>) {
  takeAny(.init(s))
}

// CHECK-LABEL: sil hidden [ossa] @$s4main17toDescriptionListyyShySSGF :
// CHECK-NOT: _setUpCast
// CHECK: apply {{%[0-9]+}}<String, Set<String>>(
// CHECK: function_ref @$ss15_arrayForceCastySayq_GSayxGr0_lF
// CHECK: apply {{%[0-9]+}}<String, any CustomStringConvertible>(
// CHECK-NOT: _setUpCast
// CHECK: } // end sil function '$s4main17toDescriptionListyyShySSGF'
func toDescriptionList(_ s: Set<String>) {
  takeDescriptions(.init(s))
}

// Base does not conform to Hashable, so Set<Base> is not a valid type.
// CHECK-LABEL: sil hidden [ossa] @$s4main10toBaseListyyShyAA7DerivedCGF :
// CHECK-NOT: _setUpCast
// CHECK: apply {{%[0-9]+}}<Derived, Set<Derived>>(
// CHECK: function_ref @$ss15_arrayForceCastySayq_GSayxGr0_lF
// CHECK: apply {{%[0-9]+}}<Derived, Base>(
// CHECK-NOT: _setUpCast
// CHECK: } // end sil function '$s4main10toBaseListyyShyAA7DerivedCGF'
func toBaseList(_ s: Set<Derived>) {
  takeBase(.init(s))
}

// AnyHashable conforms to Hashable, so the set upcast is still used here.
// CHECK-LABEL: sil hidden [ossa] @$s4main16toAnyHashableSetyShys0cD0VGShySiGF :
// CHECK: function_ref @$ss10_setUpCastyShyq_GShyxGSHRzSHR_r0_lF
// CHECK: apply {{%[0-9]+}}<Int, AnyHashable>(
// CHECK: } // end sil function '$s4main16toAnyHashableSetyShys0cD0VGShySiGF'
func toAnyHashableSet(_ s: Set<Int>) -> Set<AnyHashable> {
  let t: Set<AnyHashable> = .init(s)
  return t
}

// The type join of two Set types: Int join String is Any, and Set<Any> is not
// a valid type, so the join is Any.
// CHECK-LABEL: sil hidden [ossa] @$s4main7setJoinyyShySiG_ShySSGtF :
// CHECK-NOT: _setUpCast
// CHECK: function_ref @$ss27_allocateUninitializedArrayySayxG_BptBwlF
// CHECK: apply {{%[0-9]+}}<Any>(
// CHECK-NOT: _setUpCast
// CHECK: } // end sil function '$s4main7setJoinyyShySiG_ShySSGtF'
func setJoin(_ i: Set<Int>, _ s: Set<String>) {
  _ = [i, s]
}

// The type join of two Dictionary types: Derived join Other is Base, and Base
// does not conform to Hashable, so the join is Any.
// CHECK-LABEL: sil hidden [ossa] @$s4main17dictionaryKeyJoinyySDyAA7DerivedCSiG_SDyAA5OtherCSiGtF :
// CHECK-NOT: _dictionaryUpCast
// CHECK: function_ref @$ss27_allocateUninitializedArrayySayxG_BptBwlF
// CHECK: apply {{%[0-9]+}}<Any>(
// CHECK-NOT: _dictionaryUpCast
// CHECK: } // end sil function '$s4main17dictionaryKeyJoinyySDyAA7DerivedCSiG_SDyAA5OtherCSiGtF'
func dictionaryKeyJoin(_ d: [Derived: Int], _ o: [Other: Int]) {
  _ = [d, o]
}
