// {"kind":"emit-silgen","signature":"swift::SILFunctionConventions::getParamInfoForSILArg(unsigned int) const","signatureAssert":"Assertion failed: (index >= (getNumIndirectSILResults() + getNumIndirectSILErrorResults()) && index <= getNumSILArguments()), function getParamInfoForSILArg","signatureNext":"Lowering::SILGenFunction::emitProlog"}
// RUN: not --crash %target-swift-frontend -emit-silgen %s
enum a: Error {
}
typealias b<Error> = () -> Void
@available(SwiftStdlib 6.0, *)
struct c<d> {
  var e: d
  func f(
    g: b<a>?
  ) {
    let h =
      g ?? { () throws(a) in
        e
      }
  }
}
