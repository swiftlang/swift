// {"kind":"typecheck","original":"b9451d67","signature":"(anonymous namespace)::MultiConformanceChecker::checkAllConformances()","signatureAssert":"Assertion failed: (decl->getFormalAccess() < requiredAccess && \"witness is accessible?\"), function diagnoseWitnessFixAccessLevel","signatureNext":"TypeChecker::checkConformancesInContext"}
// The crash depends on the C++ parser's handling of this input, which ASTGen
// handles differently. Expect it to fail, so that we notice if it crashes again.
// XFAIL: parser_astgen
// RUN: not --crash %target-swift-frontend -typecheck %s
public
  protocol a
{
    b( Self)
  func b<c>(c )
}
public
  struct d: a
  public extension d {
    internal  b<c>(e: c
