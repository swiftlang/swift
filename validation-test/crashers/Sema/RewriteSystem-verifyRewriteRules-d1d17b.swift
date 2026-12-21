// {"kind":"typecheck","original":"928d9d0e","signature":"swift::rewriting::RewriteSystem::verifyRewriteRules(swift::rewriting::RewriteSystem::ValidityPolicy) const","signatureNext":"RequirementMachine::performCompletion"}
// RUN: not --crash %target-swift-frontend -typecheck %s
protocol a {
  associatedtype b
  associatedtype c
  struct d: a {
    typealias b = d
    protocol e {
      associatedtype f: a
      associatedtype Leaf where Leaf == f.b
      func g where f == d
    }
  }
}
