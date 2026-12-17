// {"kind":"typecheck","original":"ab9de65f","signature":"swift::PropertyWrapperInitializerInfoRequest::OutputType swift::Evaluator::getResultUncached<swift::PropertyWrapperInitializerInfoRequest, swift::PropertyWrapperInitializerInfoRequest::OutputType swift::evaluateOrDefault<swift::PropertyWrapperInitializerInfoRequest>(swift::Evaluator&, swift::PropertyWrapperInitializerInfoRequest, swift::PropertyWrapperInitializerInfoRequest::OutputType)::'lambda'()>(swift::PropertyWrapperInitializerInfoRequest const&, swift::PropertyWrapperInitializerInfoRequest::OutputType swift::evaluateOrDefault<swift::PropertyWrapperInitializerInfoRequest>(swift::Evaluator&, swift::PropertyWrapperInitializerInfoRequest, swift::PropertyWrapperInitializerInfoRequest::OutputType)::'lambda'())::'lambda'()::operator()() const","signatureAssert":"Assertion failed: (parentPBD->isInitializerChecked(0) && \"Initializer should to be type-checked\"), function evaluate","signatureNext":"VarDecl::getPropertyWrapperInitializerInfo"}
// RUN: not --crash %target-swift-frontend -typecheck %s
class a {
  @propertyWrapper struct b<c> {
    var wrappedValue: c
  }
  @b var d: () {
    init
  }
}
