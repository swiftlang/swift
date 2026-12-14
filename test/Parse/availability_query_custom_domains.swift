// RUN: %target-typecheck-verify-swift \
// RUN:  -enable-experimental-feature CustomAvailability \
// RUN:  -define-enabled-availability-domain EnabledDomain \
// RUN:  -define-disabled-availability-domain DisabledDomain \
// RUN:  -define-dynamic-availability-domain DynamicDomain \
// RUN:  -define-dynamic-versioned-availability-domain VersionedDomain=versioned_domain_is_available

// RUN: %if OS=macosx %{ %target-typecheck-verify-swift \
// RUN:  -enable-experimental-feature CustomAvailability \
// RUN:  -define-enabled-availability-domain EnabledDomain \
// RUN:  -define-disabled-availability-domain DisabledDomain \
// RUN:  -define-dynamic-availability-domain DynamicDomain \
// RUN:  -define-dynamic-versioned-availability-domain VersionedDomain=versioned_domain_is_available \
// RUN:  -target %target-cpu-apple-macosx13 \
// RUN:  -target-variant %target-cpu-apple-ios16-macabi %}

// REQUIRES: swift_feature_CustomAvailability

if #available(EnabledDomain) { }
if #available(DisabledDomain) { }
if #available(DynamicDomain) { }
if #available(VersionedDomain 1.0) { }
if #available(VersionedDomain 1.0.1) { }
if #available(UnknownDomain) { } // expected-error {{cannot find availability domain 'UnknownDomain'}}
// expected-error@-1 {{condition required for target platform}}

if #unavailable(EnabledDomain) { }
if #unavailable(DisabledDomain) { }
if #unavailable(DynamicDomain) { }
if #unavailable(VersionedDomain 1.0) { }
if #unavailable(UnknownDomain) { } // expected-error {{cannot find availability domain 'UnknownDomain'}}

if #available(EnabledDomain 1.0) { } // expected-error {{unexpected version number for EnabledDomain}}
if #available(VersionedDomain) { } // expected-error {{expected version number}}
if #available(VersionedDomain 1.0, *) { } // expected-error {{VersionedDomain version availability must be specified alone}}
if #available(VersionedDomain 1.0, DynamicDomain) { } // expected-error {{VersionedDomain version availability must be specified alone}}
if #available(EnabledDomain, DisabledDomain) { } // expected-error {{EnabledDomain availability must be specified alone}}

if #available(EnabledDomain, swift 5) { } // expected-error {{EnabledDomain availability must be specified alone}}

while #available(EnabledDomain) { }

guard #available(EnabledDomain) else { }
