// {"kind":"typecheck","original":"928d9d0e","signature":"swift::rewriting::RewriteSystem::verifyRewriteRules(swift::rewriting::RewriteSystem::ValidityPolicy) const","signatureNext":"RequirementMachine::performCompletion"}
// The crash depends on the C++ parser's handling of this input, which ASTGen
// handles differently. Expect it to fail, so that we notice if it crashes again.
// XFAIL: parser_astgen
// RUN: not --crash %target-swift-frontend -typecheck %s
protocol a {
  associatedtype b
  associatedtype c
  struct d: a {
    typealias b = d
    protocol e {
      associatedtype f: a
      associatedtype Leaf where Leaf == f.b
      g where f == d
    }
  }
}
