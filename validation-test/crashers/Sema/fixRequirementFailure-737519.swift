// {"kind":"typecheck","signature":"fixRequirementFailure(swift::constraints::ConstraintSystem&, swift::Type, swift::Type, swift::ASTNode, llvm::ArrayRef<swift::constraints::ConstraintLocator::PathElement>)","signatureAssert":"Assertion failed: (isa<To>(Val) && \"cast<Ty>() argument of incompatible type!\"), function cast","signatureNext":"ConstraintSystem::simplifySubclassOfConstraint"}
// RUN: not --crash %target-swift-frontend -typecheck %s
class a func b< each c : a >(_: repeat each c) b( d, repeat {
