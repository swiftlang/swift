// {"kind":"typecheck","original":"8c593692","signature":"swift::rewriting::RequirementMachine::lookupNestedType(swift::Type, swift::Identifier) const","signatureNext":"TypeResolver::resolveDeclRefTypeReprRec"}
// RUN: not --crash %target-swift-frontend -typecheck %s
protocol a {
  associatedtype b
  .
  struct c<d {
    typealias e =
  }
  struct f: a
    typealias g = c where b == f, b == b.g.e
