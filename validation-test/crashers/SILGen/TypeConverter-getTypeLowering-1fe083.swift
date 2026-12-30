// {"extraArgs":["-experimental-skip-non-inlinable-function-bodies","-enable-library-evolution","-package-name","Pkg","-enable-experimental-feature","CoroutineAccessors"],"kind":"emit-silgen","original":"562870cb","signature":"swift::Lowering::TypeConverter::getTypeLowering(swift::SILType, swift::TypeExpansionContext, swift::CanGenericSignature)","signatureAssert":"Assertion failed: (sig || !type.getASTType()->hasTypeParameter()), function getTypeLowering","signatureNext":"SILFunction::getTypeLowering"}
// RUN: not --crash %target-swift-frontend -emit-silgen -o /dev/null -experimental-skip-non-inlinable-function-bodies -enable-library-evolution -package-name Pkg -enable-experimental-feature CoroutineAccessors %s
// REQUIRES: swift_feature_CoroutineAccessors
package protocol a {
  var b: String {
    get
    yielding mutate
  }
}
