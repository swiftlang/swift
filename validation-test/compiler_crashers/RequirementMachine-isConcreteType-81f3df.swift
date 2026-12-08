// {"kind":"typecheck","signature":"swift::rewriting::RequirementMachine::isConcreteType(swift::Type, swift::ProtocolDecl const*) const","signatureNext":"InferredGenericSignatureRequest::evaluate"}
// RUN: not --crash %target-swift-frontend -typecheck %s
protocol a {
  b < c : d where c.e == Self
}
protocol f {
  associatedtype e
}
class g : f
  protocol d : f, g {
    associatedtype e
