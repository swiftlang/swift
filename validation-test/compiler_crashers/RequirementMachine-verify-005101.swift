// {"frontendArgs":["-emit-silgen"],"kind":"custom","signature":"swift::rewriting::RequirementMachine::verify(swift::rewriting::MutableTerm const&) const","signatureNext":"RequirementMachine::getConcreteType"}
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
