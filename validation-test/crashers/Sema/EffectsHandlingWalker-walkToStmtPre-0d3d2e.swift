// {"kind":"typecheck","original":"cf64db84","signature":"(anonymous namespace)::EffectsHandlingWalker<(anonymous namespace)::CheckEffectsCoverage>::walkToStmtPre(swift::Stmt*)","signatureAssert":"Assertion failed: (!RethrowDest), function setRethrows","signatureNext":"Traversal::doIt"}
// RUN: not --crash %target-swift-frontend -typecheck %s
enum a: Error {
  case b(Int)
  func c {
    lazy var Int = {
      do throws(a {
        throw .b(2
      } catch .b
      }
      , d
