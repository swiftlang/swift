// {"kind":"typecheck","original":"d996474a","signature":"swift::TypeBase::getContextSubstitutions(swift::DeclContext const*, swift::GenericEnvironment*)","signatureAssert":"Assertion failed: (!baseTy->is<LValueType>() && !baseTy->is<AnyMetatypeType>() && !baseTy->is<ErrorType>()), function getContextSubstitutions","signatureNext":"ConstraintSystem::openUnboundGenericType"}
// RUN: not --crash %target-swift-frontend -typecheck %s
protocol a
  extension a where Self ==  {
    typealias b<c> =
    0
    let d = b
