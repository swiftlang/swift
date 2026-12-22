// {"kind":"typecheck","original":"9bd24ad6","signature":"swift::Parser::parseAbstractFunctionBody(swift::AbstractFunctionDecl*, swift::optionset::OptionSet<swift::Parser::ParseDeclFlags, unsigned short>)","signatureAssert":"Assertion failed: (!Flags.contains(PD_StubOnly) && \"stub-only should parse body immediately\"), function parseAbstractFunctionBody","signatureNext":"Parser::parseDeclInit"}
// The crash is in the C++ parser, which ASTGen does not use. Expect it to
// fail, so that we notice if it crashes again.
// XFAIL: parser_astgen
// RUN: not --crash %target-swift-frontend -typecheck %s
@abi(
  init() {
  }
)
<#declaration#>
