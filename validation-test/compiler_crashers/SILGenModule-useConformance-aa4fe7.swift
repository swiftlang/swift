// {"kind":"emit-silgen","signature":"swift::Lowering::SILGenModule::useConformance(swift::SILInstruction*, swift::ProtocolConformanceRef)","signatureNext":"Lowering::SILGenModule::useConformancesFromType"}
// RUN: not --crash %target-swift-frontend -emit-silgen %s
class a<b> {
}
struct c<e> {
  typealias d = e
}
protocol f {
  associatedtype g where g == c<Int>
  associatedtype h
}
protocol i: f where h: a<g.d> {
}
