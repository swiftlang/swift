// {"kind":"typecheck","original":"7c097379","signature":"swift::ASTPrinter::printTypeRef(swift::Type, swift::TypeDecl const*, swift::Identifier, swift::PrintNameContext)","signatureAssert":"Assertion failed: (T->castTo<DynamicSelfType>()->getSelfType()->getAnyNominal() && \"protocol Self handled as GenericTypeParamDecl\"), function printTypeRef","signatureNext":"TypePrinter::visitTypeAliasType"}
// The crash depends on the C++ parser's handling of this input, which ASTGen
// handles differently. Expect it to fail, so that we notice if it crashes again.
// XFAIL: parser_astgen
// RUN: not --crash %target-swift-frontend -typecheck %s
protocol a {
  b->c
  typealias c = Self
  class d: a {
  }
}
