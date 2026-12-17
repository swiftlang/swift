// {"extraArgs":["-experimental-allow-module-with-compiler-errors"],"kind":"emit-module","original":"9efe82e1","signature":"swift::TypeVisitor<swift::serialization::Serializer::TypeSerializer, void>::visit(swift::Type)","signatureNext":"Serializer::writeASTBlockEntity"}
// RUN: not --crash %target-swift-frontend -emit-module -o /dev/null -experimental-allow-module-with-compiler-errors %s
let a = Swift
