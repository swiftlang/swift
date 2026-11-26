// {"kind":"typecheck","original":"09681508","signature":"resolveDiffParamIndices(swift::AbstractFunctionDecl*, swift::DifferentiableAttr*, swift::GenericSignature)","signatureAssert":"Assertion failed: (isa<To>(Val) && \"cast<Ty>() argument of incompatible type!\"), function cast","signatureNext":"DifferentiableAttributeTypeCheckRequest::evaluate"}
// The crash depends on the C++ parser's handling of this input, which ASTGen
// handles differently. Expect it to fail, so that we notice if it crashes again.
// XFAIL: parser_astgen
// RUN: not --crash %target-swift-frontend -typecheck %s
// REQUIRES: OS=macosx
// REQUIRES: differentiable_programming
import _Differentiation
{
  @differentiable() subscript() -> <#type#> {
    {
    }
  }
}
