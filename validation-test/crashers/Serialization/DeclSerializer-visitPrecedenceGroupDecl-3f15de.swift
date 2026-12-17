// {"kind":"emit-module","extraArgs":["-o","/dev/null","-enable-library-evolution","-experimental-lazy-typecheck"],"signature":"swift::serialization::Serializer::DeclSerializer::visitPrecedenceGroupDecl(swift::PrecedenceGroupDecl const*)","signatureAssert":"Assertion failed: (rel.Group && \"Undiagnosed invalid precedence group!\"), function visitPrecedenceGroupDecl","signatureNext":"Serializer::DeclSerializer::visit"}
// RUN: not --crash %target-swift-frontend -emit-module -o /dev/null -enable-library-evolution -experimental-lazy-typecheck %s
precedencegroup A {
  higherThan: AdditionPrecedence
}
