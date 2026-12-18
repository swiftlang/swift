// {"kind":"typecheck","original":"c82bd1f3","signature":"swift::constraints::ConstraintSystem::getType(swift::ASTNode) const","signatureAssert":"Assertion failed: (found != NodeTypes.end() && \"Expected type to have been set!\"), function getType","signatureNext":"ConstraintSystem::simplifySyntacticElementConstraint"}
// RUN: not --crash %target-swift-frontend -typecheck %s
{
  struct a {
    var b =
      if .random() {
        throw <#expression#>
      }
  }
}
