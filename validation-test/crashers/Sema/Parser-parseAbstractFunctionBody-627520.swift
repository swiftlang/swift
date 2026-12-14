// {"kind":"typecheck","original":"9bd24ad6","signature":"swift::Parser::parseAbstractFunctionBody(swift::AbstractFunctionDecl*, swift::optionset::OptionSet<swift::Parser::ParseDeclFlags, unsigned short>)","signatureAssert":"Assertion failed: (!Flags.contains(PD_StubOnly) && \"stub-only should parse body immediately\"), function parseAbstractFunctionBody","signatureNext":"Parser::parseDeclInit"}
// RUN: not --crash %target-swift-frontend -typecheck %s
@abi(
  init() {
  }
)
<#declaration#>
