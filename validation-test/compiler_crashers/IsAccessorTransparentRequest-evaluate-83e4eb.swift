// {"kind":"typecheck","original":"179716e7","signature":"swift::IsAccessorTransparentRequest::evaluate(swift::Evaluator&, swift::AccessorDecl*) const","signatureNext":"IsAccessorTransparentRequest::OutputType"}
// The crash depends on the C++ parser's handling of this input, which ASTGen
// handles differently. Expect it to fail, so that we notice if it crashes again.
// XFAIL: parser_astgen
// RUN: not --crash %target-swift-frontend -typecheck %s
public
  struct a
{
  @abi(
    b:)    public var b: <#type#> {
      didSet
    }
  )<#declaration#>
}
