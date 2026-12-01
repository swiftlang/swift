// {"frontendArgs":["-emit-silgen","-experimental-lazy-typecheck","-enable-library-evolution","-enable-experimental-feature","CoroutineAccessors"],"kind":"custom","signature":"swift::SynthesizeAccessorRequest::evaluate(swift::Evaluator&, swift::AbstractStorageDecl*, swift::AccessorKind) const","signatureAssert":"Assertion failed: (getBodyKind() == BodyKind::None), function setBodySynthesizer","signatureNext":"SynthesizeAccessorRequest::OutputType"}
// RUN: not --crash %target-swift-frontend -emit-silgen -experimental-lazy-typecheck -enable-library-evolution -enable-experimental-feature CoroutineAccessors %s
// REQUIRES: swift_feature_CoroutineAccessors
public protocol P {
  var x: Int {
    yielding borrow
  }
}
