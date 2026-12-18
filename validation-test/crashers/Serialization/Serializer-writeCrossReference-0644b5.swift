// {"extraArgs":["-experimental-allow-module-with-compiler-errors"],"kind":"emit-module","original":"1131eddc","primaryIdx":1,"signature":"swift::serialization::Serializer::writeCrossReference(swift::DeclContext const*, unsigned int)","signatureAssert":"Assertion failed: (op), function writeCrossReference","signatureNext":"Serializer::writeASTBlockEntity","splits":[19]}
// The crash depends on the C++ parser's handling of this input, which ASTGen
// handles differently. Expect it to fail, so that we notice if it crashes again.
// XFAIL: parser_astgen
// RUN: %empty-directory(%t)
// RUN: split-file %s %t
// RUN: not --crash %target-swift-frontend -emit-module -o /dev/null -experimental-allow-module-with-compiler-errors %t/main.swift -primary-file %t/x1.swift
//--- main.swift
protocol b {
  ??
}
//--- x1.swift
struct a: b {
}
