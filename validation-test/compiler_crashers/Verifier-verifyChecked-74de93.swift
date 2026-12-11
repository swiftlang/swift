// {"kind":"typecheck","signature":"(anonymous namespace)::Verifier::verifyChecked(swift::NominalTypeDecl*)","signatureNext":"Verifier::walkToDeclPost","splits":[15]}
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
