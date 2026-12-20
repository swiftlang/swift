// {"kind":"typecheck","original":"0437ada1","signature":"(anonymous namespace)::ExprRewriter::buildSingleCurryThunk(swift::Expr*, swift::Expr*, swift::DeclContext*, swift::FunctionType*, swift::FunctionType*, swift::constraints::ConstraintLocatorBuilder)","signatureAssert":"Assertion failed: (Index < Length && \"Invalid index!\"), function operator[]","signatureNext":"ExprRewriter::buildMemberRef"}
// RUN: not --crash %target-swift-frontend -typecheck %s
class a<b, each c {
    func f(_: repeat each c)
  class d: a<Never> {
    func e() {
    super.f
