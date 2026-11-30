// {"extraArgs":["-language-mode","6"],"kind":"emit-silgen","signature":"swift::Lowering::SILGenModule::useConformance(swift::SILInstruction*, swift::ProtocolConformanceRef)","signatureNext":"Lowering::SILGenModule::useConformancesFromType"}
// RUN: not --crash %target-swift-frontend -emit-silgen -language-mode 6 %s
// rdar://192004206
struct a: ~Copyable {
  var b: Int
}
_ = \a.b
