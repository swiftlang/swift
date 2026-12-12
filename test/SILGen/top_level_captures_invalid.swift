// RUN: %empty-directory(%t)
// RUN: split-file %s %t
// RUN: %target-swift-frontend -enable-sil-opaque-values -emit-silgen-ossa -sil-verify-all -verify -primary-file %t/other.swift %t/main.swift -o /dev/null
// RUN: %target-swift-frontend -enable-sil-opaque-values -emit-sil -sil-verify-all -verify -primary-file %t/other.swift %t/main.swift -o /dev/null
// RUN: %target-swift-frontend -emit-silgen -verify -primary-file %t/other.swift %t/main.swift -o /dev/null

// Make sure we diagnose this invalid use of capturing across a main.swift file.

//--- main.swift
guard let x: Int = nil else { while true { } } // expected-note {{captured value declared here}}

func capturesX() { // expected-error {{closure captures 'x' before it is declared}}
  _ = x // expected-note {{captured here}}
}

//--- other.swift
func transitiveCapture() {
  capturesX()
}
