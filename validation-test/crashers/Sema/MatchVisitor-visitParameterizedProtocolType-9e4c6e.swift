// {"kind":"typecheck","signature":"swift::TypeMatcher<(anonymous namespace)::AssociatedTypeInference::getPotentialTypeWitnessesByMatchingTypes(swift::ValueDecl*, swift::ValueDecl*)::MatchVisitor>::MatchVisitor::visitParameterizedProtocolType(swift::CanTypeWrapper<swift::ParameterizedProtocolType>, swift::Type, swift::Type)","signatureAssert":"Assertion failed: (isa<To>(Val) && \"cast<Ty>() argument of incompatible type!\"), function cast","signatureNext":"matchWitness"}
// RUN: not --crash %target-swift-frontend -typecheck %s
protocol a: Actor
  protocol b<c>: a {
    associatedtype c
  }
  protocol d {
    associatedtype c
    func e(h: c f: b<c> & Sendable
    struct g<c>: d {
        func e(h: c f: b<c>
