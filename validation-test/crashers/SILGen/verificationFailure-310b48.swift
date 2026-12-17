// {"extraArgs":["-enable-sil-opaque-values","-enable-library-evolution"],"kind":"emit-silgen","original":"f982c3ce","signature":"swift::verificationFailure(llvm::Twine const&, swift::SILInstruction const*, llvm::function_ref<void (swift::SILPrintContext&)>)","signatureNext":"SILVerifierBase::visitStructExtractInst"}
// RUN: not --crash %target-swift-frontend -emit-silgen -o /dev/null -enable-sil-opaque-values -enable-library-evolution %s
@propertyWrapper
public struct a<b> {
  public var wrappedValue: b
  public init() {
  }
}
protocol c {
  associatedtype d
  @_borrowed var e: d {
    get
  }
}
public class f<g> {
}
public struct h: c {
  @a public var e: f<h>
}
