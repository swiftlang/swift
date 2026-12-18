// {"extraArgs":["-enable-library-evolution","-enable-experimental-feature","SameElementRequirements"],"kind":"typecheck","original":"d3b89dee","signature":"swift::SubstitutionMap::get(swift::GenericSignature, swift::InFlightSubstitution&)","signatureAssert":"Assertion failed: ((replacement->hasError() || gp->isParameterPack() == replacement->is<PackType>()) && \"replacement for pack parameter must be a pack type\"), function get","signatureNext":"GenericEnvironment::getForwardingSubstitutionMap"}
// The crash depends on the C++ parser's handling of this input, which ASTGen
// handles differently. Expect it to fail, so that we notice if it crashes again.
// XFAIL: parser_astgen
// RUN: not --crash %target-swift-frontend -typecheck -enable-library-evolution -enable-experimental-feature SameElementRequirements %s
// REQUIRES: swift_feature_SameElementRequirements
public
  protocol a
{
    b<each c>(repeat each c) where repeat (each c) == Self
}
extension a {
    b(_:
