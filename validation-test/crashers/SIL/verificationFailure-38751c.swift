// {"extraArgs":["-Osize","-sil-verify-all","-enable-experimental-feature","MoveOnlyEnumDeinits"],"kind":"emit-sil","original":"218c1e2d","signature":"swift::verificationFailure(llvm::Twine const&, swift::SILInstruction const*, llvm::function_ref<void (swift::SILPrintContext&)>)","signatureNext":"SILVerifier::checkDropDeinitUses"}
// RUN: not --crash %target-swift-frontend -emit-sil -o /dev/null -Osize -sil-verify-all -enable-experimental-feature MoveOnlyEnumDeinits %s
// REQUIRES: swift_feature_MoveOnlyEnumDeinits
public struct a: ~Copyable {
}
public enum b: ~Copyable {
  case f(a)
  var c: Int {
    __consuming get {
      discard self
      return 0
    }
  }
  deinit {
  }
}
public func d(
  e: consuming b
) -> Int {
  let c = e.c
  return c
}
