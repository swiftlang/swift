// {"kind":"typecheck","original":"f3dd7802","signature":"swift::GenericSignatureImpl::GenericSignatureImpl(llvm::ArrayRef<swift::GenericTypeParamType*>, llvm::ArrayRef<swift::Requirement>, bool)","signatureAssert":"Assertion failed: (param->getIndex() == count && \"Generic parameter index mismatch\"), function GenericSignatureImpl","signatureNext":"GenericSignature::get"}
// RUN: not --crash %target-swift-frontend -typecheck %s
// REQUIRES: OS=macosx
import Distributed
func a<b>() {
  class c: DistributedActorSystem {
    typealias ResultHandler = d
    typealias SerializationRequirement = Codable
    struct d: DistributedTargetInvocationResultHandler {
      typealias SerializationRequirement = Codable
      func onReturn<e: Codable>(value: e) async throws
    }
  }
}
