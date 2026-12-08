// {"extraArgs":["-enable-library-evolution"],"kind":"emit-silgen","signature":"swift::verificationFailure(llvm::Twine const&, swift::SILInstruction const*, llvm::function_ref<void (swift::SILPrintContext&)>)","signatureNext":"SILVerifierBase::visitStructElementAddrInst"}
// RUN: not --crash %target-swift-frontend -emit-silgen -enable-library-evolution %s
@propertyWrapper
public struct a<b> {
  public var wrappedValue: b
  public init() {
  }
}
protocol c {
  @_borrowed var d: [Float] {
    get
  }
}
public struct e: c {
  @a public var d: [Float]
}
