// {"kind":"emit-silgen","signature":"swift::buildGenericSignatureWithCapturedEnvironments(swift::ASTContext&, swift::GenericSignature, llvm::ArrayRef<swift::GenericEnvironment*>)","signatureNext":"buildSILFunctionThunkType"}
// RUN: not --crash %target-swift-frontend -emit-silgen %s
protocol a {
  associatedtype b: a
}
struct c<d>: a {
  typealias b = c<c>
}
protocol e<f> {
  associatedtype f: a
  associatedtype g
  func h() -> () -> g
}
func i<d>(j: d, l: e<c<Int>>) {
  let k = l.h
}
