// {"kind":"emit-silgen","signature":"swift::Lowering::SILGenModule::useConformance(swift::SILInstruction*, swift::ProtocolConformanceRef)","signatureNext":"LazyConformanceEmitter::visitApplyInst"}
// RUN: not --crash %target-swift-frontend -emit-silgen -o /dev/null %s
struct a<b> {
}
extension a: Error where b: Error {
}
func c() {
  do throws(a<Int>) {
    throw a()
  } catch {
  }
}
