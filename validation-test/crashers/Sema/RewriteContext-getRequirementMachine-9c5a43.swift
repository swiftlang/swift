// {"kind":"typecheck","original":"97e7c1ec","signature":"swift::rewriting::RewriteContext::getRequirementMachine(swift::CanGenericSignature)","signatureNext":"GenericSignatureImpl::getReducedTypeParameter"}
// The crash depends on the C++ parser's handling of this input, which ASTGen
// handles differently. Expect it to fail, so that we notice if it crashes again.
// XFAIL: parser_astgen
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
      g
    }
  }
}
