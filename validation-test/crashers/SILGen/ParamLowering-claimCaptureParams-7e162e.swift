// {"kind":"emit-silgen","signature":"swift::Lowering::ParamLowering::claimCaptureParams(llvm::ArrayRef<swift::Lowering::ManagedValue>)","signatureAssert":"Assertion failed: (fnConv.getSILType(Params[i + firstCapture], typeExpansionContext) == captures[i].getType() && \"capture doesn't match param type\"), function claimCaptureParams","signatureNext":"Lowering::CallEmission::evaluateArguments"}
// RUN: not --crash %target-swift-frontend -emit-silgen -o /dev/null %s
public protocol a {
}
public struct b: a {
  var c: Int
}
public func d(e: Int) -> some a {
  b(c: e)
}
@_alwaysEmitIntoClient
func f() {
  var h = d
  let g = {
    h
  }()
}
