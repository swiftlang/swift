// {"kind":"typecheck","original":"ab9de65f","signature":"swift::PropertyWrapperInitializerInfoRequest::evaluate(swift::Evaluator&, swift::VarDecl*) const","signatureAssert":"Assertion failed: (parentPBD->isInitializerChecked(0) && \"Initializer should to be type-checked\"), function evaluate","signatureNext":"PropertyWrapperInitializerInfoRequest::OutputType"}
// RUN: not --crash %target-swift-frontend -typecheck %s
class a {
  @propertyWrapper struct b<c> {
    var wrappedValue: c
  }
  @b var d: () {
    init
  }
}
