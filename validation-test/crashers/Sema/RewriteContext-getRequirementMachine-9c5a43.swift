// {"kind":"typecheck","original":"97e7c1ec","signature":"swift::rewriting::RewriteContext::getRequirementMachine(swift::CanGenericSignature)","signatureNext":"GenericSignatureImpl::getReducedTypeParameter"}
// RUN: not --crash %target-swift-frontend -typecheck %s
protocol a {
  associatedtype b: a
}
class c<h>: a {
  typealias b = c<[h]>
}
class d {
  struct e<f: a> {
    extension e where f: d, f: c<Int> {
      func g
    }
  }
}
