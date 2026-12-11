// {"extraArgs":["-experimental-allow-module-with-compiler-errors","-emit-module-path","/dev/null"],"kind":"emit-sil","original":"1131eddc","primaryIdx":1,"signature":"swift::serialization::Serializer::writeCrossReference(swift::DeclContext const*, unsigned int)","signatureAssert":"Assertion failed: (op), function writeCrossReference","signatureNext":"Serializer::writeASTBlockEntity","splits":[19]}
// RUN: %empty-directory(%t)
// RUN: split-file %s %t
// RUN: not --crash %target-swift-frontend -emit-sil -experimental-allow-module-with-compiler-errors -emit-module-path /dev/null %t/main.swift -primary-file %t/x1.swift
//--- main.swift
protocol b {
  ??
}
//--- x1.swift
struct a: b {
}
