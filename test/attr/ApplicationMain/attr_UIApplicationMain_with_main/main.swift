// expected-note{{top-level code defined in this source file}}
// expected-note@-1{{pass '-parse-as-library' to compiler invocation if this is intentional}}
// RUN: %target-swift-frontend(mock-sdk: %clang-importer-sdk) -typecheck -verify %s %S/delegate.swift
// RUN: %target-swift-frontend(mock-sdk: %clang-importer-sdk) -typecheck -verify %s %S/delegate.swift -enable-upcoming-feature DeprecateApplicationMain -verify-additional-prefix deprecated-

// REQUIRES: objc_interop
// REQUIRES: swift_feature_DeprecateApplicationMain

hi()
