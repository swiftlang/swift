// {"extraArgs":["-sil-verify-all"],"kind":"emit-irgen","original":"bf1b1dd1","signature":"swift::verificationFailure(llvm::Twine const&, swift::SILInstruction const*, llvm::function_ref<void (swift::SILPrintContext&)>)","signatureNext":"SILVerifier::requireABICompatibleFunctionTypes"}
// RUN: not --crash %target-swift-frontend -emit-irgen -o /dev/null -sil-verify-all %s
// REQUIRES: OS=macosx
import _Differentiation
public struct a<b> {
  public class c: Differentiable {
    var d = 1.0
    var e = 0.5
    var f = 0.25
    var g = 0x1p2
    public var h = 0.0
  }
}
