// {"kind":"typecheck","original":"444023ff","signature":"swift::ASTWalker::PostWalkResult<swift::TupleElementExpr*> (anonymous namespace)::Verifier::dispatchVisitPost<swift::TupleElementExpr*>(swift::TupleElementExpr*)","signatureNext":"Verifier::walkToExprPost"}
// RUN: not --crash %target-swift-frontend -typecheck %s
func a<each b>(_: Int, c: repeat each b) -> (Int, repeat each b) {
}
func d(e: Int) {
  a(e).0
}
