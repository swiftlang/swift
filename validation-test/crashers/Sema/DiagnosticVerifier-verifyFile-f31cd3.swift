// {"frontendArgs":["-typecheck","-verify","-verify-child-notes"],"kind":"custom","signature":"swift::DiagnosticVerifier::verifyFile(unsigned int)","signatureNext":"DiagnosticVerifier::finishProcessing","splits":[61]}
// RUN: %empty-directory(%t)
// RUN: split-file %s %t
// RUN: not --crash %target-swift-frontend -typecheck -verify -verify-child-notes %t/a.swift -primary-file %t/b.swift
//--- a.swift
struct S {} // expected-note {{'S' previously declared here}}
//--- b.swift
struct S {}
