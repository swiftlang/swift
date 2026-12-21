// DEFINE: %{domains} = \
// DEFINE:  -define-enabled-availability-domain EnabledDomain \
// DEFINE:  -define-always-enabled-availability-domain AlwaysEnabledDomain \
// DEFINE:  -define-disabled-availability-domain DisabledDomain \
// DEFINE:  -define-dynamic-availability-domain DynamicDomain \
// DEFINE:  -define-dynamic-versioned-availability-domain VersionedDomain=versioned_domain_is_available

// RUN: %empty-directory(%t)

// RUN: %target-swift-frontend -emit-module -o %t -module-name Library %s -DLIBRARY \
// RUN:  -enable-experimental-feature CustomAvailability %{domains}

// RUN: %target-typecheck-verify-swift -I %t -enable-experimental-feature CustomAvailability \
// RUN:  %{domains}

// RUN: not %target-swift-frontend -typecheck -I %t -enable-experimental-feature CustomAvailability %s > %t/missing.log 2>&1
// RUN: %FileCheck %s < %t/missing.log

// REQUIRES: swift_feature_CustomAvailability

#if LIBRARY

@available(EnabledDomain)
public func availableInEnabledDomain() { }

@available(AlwaysEnabledDomain)
public func availableInAlwaysEnabledDomain() { }

@available(VersionedDomain 2.0)
public func availableInVersionedDomain2() { }

@available(VersionedDomain, introduced: 1.0, deprecated: 2.0)
public func deprecatedInVersionedDomain2() { }

#else
import Library

func test1() { // expected-note{{add '@available' attribute to enclosing global function}}
  availableInEnabledDomain() // expected-error{{'availableInEnabledDomain()' is only available in EnabledDomain}}
  // expected-note@-1{{add 'if #available' version check}}
  availableInAlwaysEnabledDomain()
}

@available(EnabledDomain)
func test2() {
  availableInEnabledDomain()
  availableInAlwaysEnabledDomain()
}

func test3() { // expected-note{{add '@available' attribute to enclosing global function}}
  availableInVersionedDomain2() // expected-error{{'availableInVersionedDomain2()' is only available in VersionedDomain 2.0 or newer}}
  // expected-note@-1{{add 'if #available' version check}}

  if #available(VersionedDomain 1.0) {
    deprecatedInVersionedDomain2()
  }

  if #available(VersionedDomain 2.0) {
    availableInVersionedDomain2()
    deprecatedInVersionedDomain2() // expected-warning{{'deprecatedInVersionedDomain2()' is deprecated}}
  }
}

#endif

// CHECK: error: cannot find availability domain 'EnabledDomain'
// CHECK: error: cannot find availability domain 'VersionedDomain'
// CHECK: error: cannot find availability domain 'VersionedDomain'
// CHECK: warning: ignoring unresolved custom availability domain 'EnabledDomain'
// CHECK: warning: ignoring unresolved custom availability domain 'AlwaysEnabledDomain'
// CHECK: warning: ignoring unresolved custom availability domain 'VersionedDomain'
// CHECK: warning: ignoring unresolved custom availability domain 'VersionedDomain'
