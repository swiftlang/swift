// RUN: %target-typecheck-verify-swift

// Without the `ProtocolMetatypeExtensions` experimental feature, only a protocol
// marked @com may carry a protocol metatype extension. A bare metatype
// extension on a non-@com protocol is rejected.

protocol P {}

extension P.Protocol {} // expected-error {{protocol metatype extensions are reserved for COM, or can be enabled with '-enable-experimental-feature ProtocolMetatypeExtensions'}}
