// {"kind":"typecheck","original":"dc8eb996","signature":"swift::constraints::ConstraintSystem::applySolution(swift::constraints::Solution&, swift::constraints::SyntacticElementTarget)","signatureNext":"TypeChecker::typeCheckTarget"}
// RUN: not --crash %target-swift-frontend -typecheck %s
func a<each b, each c>(d: repeat each b,
_: repeat each c
)
-> (repeat(each b(repeat each c)))
func e<each g>(f: repeat each g) {
  a(d: repeat each f
