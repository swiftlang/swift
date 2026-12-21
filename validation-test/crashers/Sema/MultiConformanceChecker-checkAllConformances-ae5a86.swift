// {"kind":"typecheck","original":"b9451d67","signature":"(anonymous namespace)::MultiConformanceChecker::checkAllConformances()","signatureAssert":"Assertion failed: (decl->getFormalAccess() < requiredAccess && \"witness is accessible?\"), function diagnoseWitnessFixAccessLevel","signatureNext":"TypeChecker::checkConformancesInContext"}
// RUN: not --crash %target-swift-frontend -typecheck %s
public
  protocol a
{
    func b( Self)
  func b<c>(_: c )
}
public
  struct d: a
  public extension d {
    internal  func b<c>(e: c
