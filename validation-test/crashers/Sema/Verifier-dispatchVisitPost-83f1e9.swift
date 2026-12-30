// {"kind":"typecheck","original":"c3ce9d81","signature":"swift::ASTWalker::PostWalkResult<swift::TypeExpr*> (anonymous namespace)::Verifier::dispatchVisitPost<swift::TypeExpr*>(swift::TypeExpr*)","signatureNext":"Verifier::walkToExprPost"}
// RUN: not --crash %target-swift-frontend -typecheck %s
var a: String?
func b<c>(
  d: String
) -> c {
  UnsafePointer(a)
  if let d {
  }
}
