// {"kind":"complete","original":"ea5a0e6f","signature":"(anonymous namespace)::TypeSubstituter::transformDependentMemberType(swift::DependentMemberType*, swift::TypePosition)","signatureAssert":"Assertion failed: (assocType), function transformDependentMemberType","signatureNext":"TypeTransform::doIt"}
// RUN: not --crash %target-swift-ide-test -code-completion -batch-code-completion -skip-filecheck -code-completion-diagnostics -source-filename %s
struct a {
  typealias b<c> = (
    #^^#: <#type#>
  )
  struct d<each e> {
    typealias i<each f> = (repeat b<(each e).g>)
  }
  func
    h<each e: d<repeat each e>.i<>>()
}
