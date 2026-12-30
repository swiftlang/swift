// {"extraArgs":["-enable-sil-opaque-values"],"kind":"emit-silgen","signature":"swift::Lowering::ParamLowering::claimCaptureParams(llvm::ArrayRef<swift::Lowering::ManagedValue>)","signatureAssert":"Assertion failed: (fnConv.getSILType(Params[i + firstCapture], typeExpansionContext) == captures[i].getType() && \"capture doesn't match param type\"), function claimCaptureParams","signatureNext":"Lowering::CallEmission::evaluateArguments"}
// RUN: not --crash %target-swift-frontend -emit-silgen -o /dev/null -enable-sil-opaque-values %s
struct a {
  var b: Int {
    init {
      defer {
        b
      }
    }
    get {
    }
  }
}
