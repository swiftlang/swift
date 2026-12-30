// {"kind":"typecheck","original":"6711bf48","signature":"swift::InterfaceTypeRequest::evaluate(swift::Evaluator&, swift::ValueDecl*) const","signatureAssert":"Assertion failed: (!type->hasTypeParameter() && \"no generic environment provided for type with type parameters\"), function mapTypeIntoEnvironment","signatureNext":"ValueDecl::getInterfaceType"}
// RUN: not --crash %target-swift-frontend -typecheck %s
struct a
  protocol b {
    associatedtype c
  }
  extension b {
    static
    func main() throws(c
  }
  @main struct d: b {
    typealias c = a
