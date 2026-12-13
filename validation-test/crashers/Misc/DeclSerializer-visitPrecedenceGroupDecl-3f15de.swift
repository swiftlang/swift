// {"frontendArgs":["-emit-module","-enable-library-evolution","-experimental-lazy-typecheck","-emit-module-path","/dev/null"],"kind":"custom","signature":"swift::serialization::Serializer::DeclSerializer::visitPrecedenceGroupDecl(swift::PrecedenceGroupDecl const*)","signatureAssert":"Assertion failed: (rel.Group && \"Undiagnosed invalid precedence group!\"), function visitPrecedenceGroupDecl","signatureNext":"Serializer::DeclSerializer::visit"}
// RUN: not --crash %target-swift-frontend -emit-module -enable-library-evolution -experimental-lazy-typecheck -emit-module-path /dev/null %s
precedencegroup A {
  higherThan: AdditionPrecedence
}
