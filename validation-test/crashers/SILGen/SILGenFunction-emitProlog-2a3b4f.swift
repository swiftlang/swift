// {"kind":"emit-silgen","original":"0094900a","signature":"swift::Lowering::SILGenFunction::emitProlog(swift::DeclContext*, swift::CaptureInfo, swift::ParameterList*, swift::ParamDecl*, swift::Type, std::__1::optional<swift::Type>, swift::SourceLoc)","signatureAssert":"Assertion failed: (value->getOwnershipKind() == OwnershipKind::None && \"Addresses always have trivial ownership\"), function forBorrowedAddressRValue","signatureNext":"Lowering::SILGenFunction::emitClosure"}
// RUN: not --crash %target-swift-frontend -emit-silgen -o /dev/null %s
enum a: Error {
}
@available(SwiftStdlib 6.0, *)
func b<each c>(
  d: repeat each c,
  e: (Any) -> Int
) {
  var f: [() throws(a) -> Int]
  repeat f.append { () throws(a) in
    e(each d)
  }
}
