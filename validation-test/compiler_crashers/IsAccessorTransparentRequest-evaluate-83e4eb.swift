// {"kind":"typecheck","original":"179716e7","signature":"swift::IsAccessorTransparentRequest::evaluate(swift::Evaluator&, swift::AccessorDecl*) const","signatureNext":"IsAccessorTransparentRequest::OutputType"}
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
