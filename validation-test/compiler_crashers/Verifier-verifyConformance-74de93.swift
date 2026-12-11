// {"kind":"typecheck","signature":"(anonymous namespace)::Verifier::verifyConformance(swift::Decl*, swift::ProtocolConformance*)","signatureNext":"Verifier::verifyChecked","splits":[15]}
// RUN: %empty-directory(%t)
// RUN: split-file %s %t
// RUN: not --crash %target-swift-frontend -typecheck %t/main.swift %t/x1.swift
//--- main.swift
struct C: A {
}
//--- x1.swift
protocol A {
  struct B {
  }
}
