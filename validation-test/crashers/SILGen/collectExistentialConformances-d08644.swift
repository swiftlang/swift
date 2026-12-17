// {"extraArgs":["-default-isolation","MainActor","-enable-experimental-feature","MoveOnlyClasses"],"kind":"emit-silgen","original":"09cae1af","signature":"swift::collectExistentialConformances(swift::CanType, swift::CanType, bool)","signatureAssert":"Assertion failed: (conformance), function collectExistentialConformances","signatureNext":"Lowering::SILGenFunction::emitIsolatingDestructor"}
// RUN: not --crash %target-swift-frontend -emit-silgen -default-isolation MainActor -enable-experimental-feature MoveOnlyClasses %s
// REQUIRES: swift_feature_MoveOnlyClasses
class a: ~Copyable {
}
