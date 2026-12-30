// {"extraArgs":["-enable-experimental-feature","SameElementRequirements"],"kind":"typecheck","original":"797fe2f7","signature":"swift::rewriting::PropertyMap::computeConstraintTermForTypeWitness(swift::rewriting::Term, swift::RequirementKind, swift::CanType, swift::CanType, swift::rewriting::MutableTerm const&, llvm::ArrayRef<swift::rewriting::Term>, swift::rewriting::RewritePath&) const","signatureAssert":"Assertion failed: (Ptr && \"Cannot dereference a null Type!\"), function operator->","signatureNext":"PropertyMap::concretizeTypeWitnessInConformance"}
// RUN: not --crash %target-swift-frontend -typecheck -enable-experimental-feature SameElementRequirements %s
// REQUIRES: swift_feature_SameElementRequirements
protocol a {
  associatedtype b
}
struct c < d : a, each e where repeat (each e) == d {
  func f(_: c) where
