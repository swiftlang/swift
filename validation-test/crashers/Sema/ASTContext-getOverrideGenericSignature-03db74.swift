// {"kind":"typecheck","original":"5a876c69","signature":"swift::ASTContext::getOverrideGenericSignature(swift::NominalTypeDecl const*, swift::NominalTypeDecl const*, swift::GenericSignature, swift::GenericParamList const*)","signatureNext":"TypeChecker::addImplicitConstructors"}
// RUN: not --crash %target-swift-frontend -typecheck %s
class a<b, c> {
  init() where b == c?
  class d<e>: a<e, e> {
  }
}
