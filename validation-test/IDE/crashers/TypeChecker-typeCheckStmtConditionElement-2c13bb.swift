// {"kind":"complete","original":"c299ac55","signature":"swift::TypeChecker::typeCheckStmtConditionElement(swift::StmtConditionElement&, bool&, swift::DeclContext*)","signatureAssert":"Assertion failed: (!elt.getPattern()->hasType() && \"the pattern binding condition is already type checked\"), function typeCheckPatternBindingStmtConditionElement","signatureNext":"StmtChecker::typeCheckASTNode"}
// RUN: not --crash %target-swift-ide-test -code-completion -batch-code-completion -skip-filecheck -code-completion-diagnostics -source-filename %s
struct a {
    b(
      a  -> a = {
        func c {
          guard
            let d =
              #^^#
            return d
          }
          $0
