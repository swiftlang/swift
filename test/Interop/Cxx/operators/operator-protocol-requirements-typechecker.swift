// RUN: %target-typecheck-verify-swift \
// RUN:   -suppress-warnings -suppress-notes \
// RUN:   -I %S/Inputs -cxx-interoperability-mode=default

import MemberInline

protocol HasPointee { var pointee: CInt { get } }
func reqPointee<T: HasPointee>(_ _: T) {}

protocol HasSucc { func successor() -> Self }
func reqSucc<T: HasSucc>(_ _: T) {}

extension ClassWithOperatorStarAvailable : HasPointee {}
extension ClassWithOperatorStarAvailable : HasSucc {} // expected-error {{does not conform to protocol}}

extension DerivedClassWithOperatorStarAvailable : HasPointee {}
extension DerivedClassWithOperatorStarAvailable : HasSucc {} // expected-error {{does not conform to protocol}}

extension ClassWithOperatorStarUnavailable : HasPointee {} // expected-error {{does not conform to protocol}}
                                                           // expected-error@-1 {{unavailable property}}
extension ClassWithOperatorStarUnavailable : HasSucc {} // expected-error {{does not conform to protocol}}

extension DerivedClassWithOperatorStarUnavailable : HasPointee {} // expected-error {{does not conform to protocol}}
                                                                  // expected-error@-1 {{unavailable property}}
extension DerivedClassWithOperatorStarUnavailable : HasSucc {} // expected-error {{does not conform to protocol}}

extension ClassWithSuccessorAvailable : HasPointee {} // expected-error {{does not conform to protocol}}
extension ClassWithSuccessorAvailable : HasSucc {}

extension ClassWithSuccessorUnavailable : HasPointee {} // expected-error {{does not conform to protocol}}
extension ClassWithSuccessorUnavailable : HasSucc {} // expected-error {{does not conform to protocol}}
                                                     // expected-error@-1 {{unavailable instance method}}

// A Swift operator with the same signature as the one synthesized from a C++
// member operator shadows it, even though the C++ `const T &` parameter is
// addressable, so neither the conformance nor the call is ambiguous.
extension ClassWithOperatorEqualsParamUnnamed : @retroactive Equatable {
  public static func ==(lhs: Self, rhs: Self) -> Bool { true }
}
func compare(_ a: ClassWithOperatorEqualsParamUnnamed,
             _ b: ClassWithOperatorEqualsParamUnnamed) -> Bool {
  a == b
}
