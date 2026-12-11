// {"frontendArgs":["-emit-sil","-emit-module-path","/dev/null","-enable-library-evolution","-experimental-lazy-typecheck"],"kind":"custom","signature":"swift::serialization::Serializer::DeclSerializer::writeDeclAttribute(swift::Decl const*, swift::DeclAttribute const*)","signatureAssert":"Assertion failed: (attr->getOriginalFunction() && \"`@transpose` attribute should have original declaration set \" \"during construction or parsing\"), function writeDeclAttribute","signatureNext":"Serializer::DeclSerializer::visit"}
// RUN: not --crash %target-swift-frontend -emit-sil -emit-module-path /dev/null -enable-library-evolution -experimental-lazy-typecheck %s
// REQUIRES: differentiable_programming
import _Differentiation
func a(_ x: Float) -> Float {
  x
}
@transpose(of: a, wrt: 0)
func b(v: Float) -> Float {
  v
}
