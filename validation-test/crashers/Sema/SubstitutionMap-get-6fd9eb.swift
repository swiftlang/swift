// {"extraArgs":["-enable-library-evolution","-enable-experimental-feature","SameElementRequirements"],"kind":"typecheck","original":"d3b89dee","signature":"swift::SubstitutionMap::get(swift::GenericSignature, swift::InFlightSubstitution&)","signatureAssert":"Assertion failed: ((replacement->hasError() || gp->isParameterPack() == replacement->is<PackType>()) && \"replacement for pack parameter must be a pack type\"), function get","signatureNext":"GenericEnvironment::getForwardingSubstitutionMap"}
// RUN: not --crash %target-swift-frontend -typecheck -enable-library-evolution -enable-experimental-feature SameElementRequirements %s
// REQUIRES: swift_feature_SameElementRequirements
public
  protocol a
{
    func b<each c>(_: repeat each c) where repeat (each c) == Self
}
extension a {
    func b(_:
