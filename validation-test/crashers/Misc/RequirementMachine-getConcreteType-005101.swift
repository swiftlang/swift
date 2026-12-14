// {"frontendArgs":["-emit-silgen"],"kind":"custom","signature":"swift::rewriting::RequirementMachine::getConcreteType(swift::Type, llvm::ArrayRef<swift::GenericTypeParamType*>, swift::ProtocolDecl const*) const","signatureNext":"distributedThunkShouldBeNonisolatedNonsending"}
// RUN: not --crash %target-swift-frontend -emit-silgen %s
// REQUIRES: concurrency
// REQUIRES: distributed
import Distributed
protocol P {
}
extension P where Self: DistributedActor {
  distributed func f() {
  }
}
