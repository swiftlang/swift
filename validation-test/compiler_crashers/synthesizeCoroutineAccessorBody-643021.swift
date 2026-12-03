// {"extraArgs":["-enable-library-evolution"],"kind":"typecheck","original":"2cc3f5c7","signature":"synthesizeCoroutineAccessorBody(swift::AccessorDecl*, swift::ASTContext&)","signatureNext":"synthesizeAccessorBody"}
// RUN: not --crash %target-swift-frontend -typecheck -enable-library-evolution %s
@abi(let a) public var a = 7 {
  didSet
}
