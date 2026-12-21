// {"kind":"typecheck","original":"7c097379","signature":"swift::ASTPrinter::printTypeRef(swift::Type, swift::TypeDecl const*, swift::Identifier, swift::PrintNameContext)","signatureAssert":"Assertion failed: (T->castTo<DynamicSelfType>()->getSelfType()->getAnyNominal() && \"protocol Self handled as GenericTypeParamDecl\"), function printTypeRef","signatureNext":"TypePrinter::visitTypeAliasType"}
// RUN: not --crash %target-swift-frontend -typecheck %s
protocol a {
  func b->c
  typealias c = Self
  class d: a {
  }
}
