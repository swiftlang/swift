// {"kind":"typecheck","original":"3103f70a","signature":"swift::constraints::ConstraintSystem::getType(swift::ASTNode) const","signatureAssert":"Assertion failed: (found != NodeTypes.end() && \"Expected type to have been set!\"), function getType","signatureNext":"RequirementFailure::getDeclRef"}
// RUN: not --crash %target-swift-frontend -typecheck %s
struct a<b>: ~Escapable {
}
c {
  (d: UnsafeMutablePointer<a>) -> e in
}
