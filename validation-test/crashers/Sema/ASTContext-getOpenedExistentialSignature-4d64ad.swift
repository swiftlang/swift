// {"kind":"typecheck","original":"61157818","signature":"swift::ASTContext::getOpenedExistentialSignature(swift::Type)","signatureNext":"ExistentialArchetypeType::get"}
// RUN: not --crash %target-swift-frontend -typecheck %s
protocol a<b, Dual {
  associatedtype b: a where b.b == Dual
  associatedtype Dual
}
func c<d>( Int, _ i: d) -> (a<d, d> Any) {
  var j: [Any]
  let e = i
  let f = e
  let (h, g) = c(1,    f)
  j.append(h
