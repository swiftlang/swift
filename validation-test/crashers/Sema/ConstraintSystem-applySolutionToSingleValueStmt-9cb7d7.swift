// {"kind":"typecheck","original":"d852530c","signature":"swift::constraints::ConstraintSystem::applySolutionToSingleValueStmt(swift::SingleValueStmtExpr*, swift::constraints::SyntacticElementTargetRewriter&)","signatureNext":"ExprWalker::walkToExprPre"}
// RUN: not --crash %target-swift-frontend -typecheck %s
// REQUIRES: OS=macosx
import Foundation
func a(b: Int) -> String {
  withCheckedThrowingContinuation { c in
    let d = DispatchQueue().async {
      if b < 0 {
        c.resume
      } else {
        e
      }
    }
  }
}
