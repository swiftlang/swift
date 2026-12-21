// {"kind":"typecheck","original":"ac662051","signature":"swift::TypeDecl::getName() const","signatureAssert":"Assertion failed: (CapturedExpansions.count(func) == 0 && \"Cannot reset captured expansions\"), function setCapturedExpansions"}
// RUN: not --crash %target-swift-frontend -typecheck %s
extension {
func a() {
{ ( repeat {
