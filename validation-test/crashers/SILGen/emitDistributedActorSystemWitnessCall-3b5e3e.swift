// {"extraArgs":["-enable-library-evolution","-experimental-skip-non-inlinable-function-bodies","-experimental-lazy-typecheck"],"kind":"emit-silgen","signature":"swift::emitDistributedActorSystemWitnessCall(swift::SILBuilder&, swift::SILLocation, swift::DeclName, swift::SILValue, swift::SILType, llvm::ArrayRef<swift::SILValue>, std::__1::optional<swift::SILValue>, std::__1::optional<std::__1::pair<swift::SILBasicBlock*, swift::SILBasicBlock*>>)","signatureAssert":"Assertion failed: (!systemConfRef.isInvalid() && \"Missing conformance to `DistributedActorSystem`\"), function emitDistributedActorSystemWitnessCall","signatureNext":"Lowering::SILGenFunction::emitDistributedActorSystemResignIDCall"}
// RUN: not --crash %target-swift-frontend -emit-silgen -o /dev/null -enable-library-evolution -experimental-skip-non-inlinable-function-bodies -experimental-lazy-typecheck %s
// REQUIRES: OS=macosx
import Distributed
public distributed actor a {
  public distributed func b() {
  }
}
