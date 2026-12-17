// {"kind":"typecheck","original":"03ece0b0","signature":"swift::rewriting::RewriteContext::getMutableTermForType(swift::CanType, swift::ProtocolDecl const*)","signatureAssert":"Assertion failed: (proto->getSelfInterfaceType()->isEqual(paramType)), function getMutableTermForType","signatureNext":"RuleBuilder::addRequirement"}
// RUN: not --crash %target-swift-frontend -typecheck %s
protocol a {
  struct b<c, d> {
    extension <#type#> {
      protocol e where f == d {
      }
    }
  }
}
