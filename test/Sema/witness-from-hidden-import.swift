// RUN: %empty-directory(%t)
// RUN: split-file --leading-lines %s %t

/// Build the libraries.
// RUN: %target-swift-frontend -emit-module %t/Base.swift -o %t \
// RUN:   -enable-library-evolution
// RUN: %target-swift-frontend -emit-module %t/Extras.swift -o %t -I %t \
// RUN:   -enable-library-evolution

/// Check diagnostics.
// RUN: %target-swift-frontend -typecheck %t/ImplementationOnly.swift -I %t \
// RUN:   -enable-library-evolution -swift-version 6 \
// RUN:   -verify -verify-ignore-unrelated -verify-additional-prefix swift6-
// RUN: %target-swift-frontend -typecheck %t/InternalImport.swift -I %t \
// RUN:   -enable-library-evolution -swift-version 6 -package-name pkg \
// RUN:   -verify -verify-ignore-unrelated
// RUN: %target-swift-frontend -typecheck %t/PackageImport.swift -I %t \
// RUN:   -enable-library-evolution -swift-version 6 -package-name pkg \
// RUN:   -verify -verify-ignore-unrelated
// RUN: %target-swift-frontend -typecheck %t/SPIOnlyImport.swift -I %t \
// RUN:   -enable-library-evolution -swift-version 6 \
// RUN:   -experimental-spi-only-imports -verify -verify-ignore-unrelated
// RUN: %target-swift-frontend -typecheck %t/SPIImport.swift -I %t \
// RUN:   -enable-library-evolution -swift-version 6 \
// RUN:   -verify -verify-ignore-unrelated
// RUN: %target-swift-frontend -typecheck %t/PublicImport.swift -I %t \
// RUN:   -enable-library-evolution -swift-version 6 -package-name pkg \
// RUN:   -verify -verify-ignore-unrelated
// RUN: %target-swift-frontend -typecheck %t/HiddenType.swift -I %t \
// RUN:   -enable-library-evolution -swift-version 6 \
// RUN:   -verify -verify-ignore-unrelated

/// Library evolution doesn't change the diagnostics.
// RUN: %target-swift-frontend -typecheck %t/NonResilient.swift -I %t \
// RUN:   -swift-version 6 -verify -verify-ignore-unrelated

/// The diagnostic is an error in the future language mode.
// RUN: %if swift_future %{ \
// RUN:   %target-swift-frontend -typecheck %t/ImplementationOnly.swift -I %t \
// RUN:     -enable-library-evolution -swift-version future \
// RUN:     -verify -verify-ignore-unrelated -verify-additional-prefix future- \
// RUN: %}

//--- Base.swift

public struct S {
  public init() {}
}

public protocol ProtoWithDefault {
  func defaulted()
}

//--- Extras.swift

import Base

extension S {
  public func method() {}
  public var property: Int { 0 }
  public struct Nested {}
  @_spi(X) public func spiMethod() {}
}

extension ProtoWithDefault {
  public func defaulted() {}
}

//--- ImplementationOnly.swift

public import Base
@_implementationOnly import Extras // expected-warning {{'@_implementationOnly' is deprecated, use 'internal import' instead}}

public protocol P {
  func method() // expected-note {{requirement 'method()' declared here}}
  var property: Int { get } // expected-note {{requirement 'property' declared here}}
}

extension S: P {}
// expected-swift6-warning@-1 {{cannot use instance method 'method()' to satisfy a requirement of protocol 'P' in a public or '@usableFromInline' conformance; 'Extras' has been imported as implementation-only; this will be an error in a future Swift language mode}}{{group-name=WitnessFromHiddenImport}}
// expected-swift6-warning@-2 {{cannot use property 'property' to satisfy a requirement of protocol 'P' in a public or '@usableFromInline' conformance; 'Extras' has been imported as implementation-only; this will be an error in a future Swift language mode}}
// expected-future-error@-3 {{cannot use instance method 'method()' to satisfy a requirement of protocol 'P' in a public or '@usableFromInline' conformance; 'Extras' has been imported as implementation-only}}
// expected-future-error@-4 {{cannot use property 'property' to satisfy a requirement of protocol 'P' in a public or '@usableFromInline' conformance; 'Extras' has been imported as implementation-only}}

/// `@usableFromInline` protocols are printed in the module interface. In the
/// future language mode, imports are internal by default, so access checking
/// diagnoses the witness instead.
@usableFromInline internal protocol UsableFromInlineP {
  func method() // expected-swift6-note {{requirement 'method()' declared here}}
}

extension S: UsableFromInlineP {}
// expected-swift6-warning@-1 {{cannot use instance method 'method()' to satisfy a requirement of protocol 'UsableFromInlineP' in a public or '@usableFromInline' conformance; 'Extras' has been imported as implementation-only; this will be an error in a future Swift language mode}}
// expected-future-error@-2 {{instance method 'method()' must be declared '@usableFromInline' because it matches a requirement in protocol 'UsableFromInlineP'}}

//--- InternalImport.swift

import Base
internal import Extras
// expected-note@-1 4 {{instance method 'method()' imported as 'internal' from 'Extras' here}}
// expected-note@-2 {{struct 'Nested' imported as 'internal' from 'Extras' here}}
// expected-note@-3 {{instance method 'defaulted()' imported as 'internal' from 'Extras' here}}

public protocol P {
  func method() // expected-note {{requirement 'method()' declared here}}
}

extension S: P {} // expected-warning {{cannot use instance method 'method()' to satisfy a requirement of protocol 'P' in a public or '@usableFromInline' conformance; 'Extras' was not imported publicly}}

/// Type witnesses are checked too.
public protocol HasNested {
  associatedtype Nested // expected-note {{requirement 'Nested' declared here}}
}

extension S: HasNested {} // expected-warning {{cannot use struct 'Nested' to satisfy a requirement of protocol 'HasNested' in a public or '@usableFromInline' conformance; 'Extras' was not imported publicly}}

/// A conformance that is implied by a conformance to an internal protocol is
/// printed in the module interface.
public protocol Q {
  func method() // expected-note {{requirement 'method()' declared here}}
}

internal protocol InternalRefinesQ: Q {}

extension S: InternalRefinesQ {} // expected-warning {{cannot use instance method 'method()' to satisfy a requirement of protocol 'Q' in a public or '@usableFromInline' conformance; 'Extras' was not imported publicly}}

/// SPI conformances are printed in the private module interface, which doesn't
/// include internal imports.
public protocol R {
  func method() // expected-note {{requirement 'method()' declared here}}
}

@_spi(Private)
extension S: R {} // expected-warning {{cannot use instance method 'method()' to satisfy a requirement of protocol 'R' in an SPI conformance; 'Extras' was not imported publicly}}

@_spi(Private)
public protocol SPIProto {
  func method() // expected-note {{requirement 'method()' declared here}}
}

@_spi(Private)
extension S: SPIProto {} // expected-warning {{cannot use instance method 'method()' to satisfy a requirement of protocol 'SPIProto' in an SPI conformance; 'Extras' was not imported publicly}}

/// Default implementations in protocol extensions are witnesses too.
public struct Local: ProtoWithDefault {} // expected-warning {{cannot use instance method 'defaulted()' to satisfy a requirement of protocol 'ProtoWithDefault' in a public or '@usableFromInline' conformance; 'Extras' was not imported publicly}}

/// Witnesses of `@usableFromInline` protocols that are imported non-publicly
/// are already diagnosed by access checking.
@usableFromInline internal protocol UsableFromInlineP {
  func method()
}

extension S: UsableFromInlineP {} // expected-error {{instance method 'method()' must be declared '@usableFromInline' because it matches a requirement in protocol 'UsableFromInlineP'}}

/// Conformances that clients can't see are fine.
internal protocol InternalP {
  func method()
}

extension S: InternalP {}

/// FIXME: Package conformances are printed in the package module interface,
/// which doesn't include internal imports.
package protocol PackageP {
  func method()
}

extension S: PackageP {}

//--- PackageImport.swift

/// No diagnostics, including no warning about an unused package import.
public import Base
package import Extras

package protocol PackageP {
  var property: Int { get }
}

extension S: PackageP {}

//--- SPIOnlyImport.swift

import Base
@_spiOnly import Extras

public protocol P {
  func method() // expected-note {{requirement 'method()' declared here}}
}

extension S: P {} // expected-warning {{cannot use instance method 'method()' to satisfy a requirement of protocol 'P' in a public or '@usableFromInline' conformance; 'Extras' was imported for SPI only}}

/// SPI conformances are only printed in the private module interface, which
/// includes `@_spiOnly` imports.
@_spi(Private)
public protocol SPIProto {
  var property: Int { get }
}

@_spi(Private)
extension S: SPIProto {}

public protocol R {
  func method()
}

@_spi(Private)
extension S: R {}

//--- SPIImport.swift

public import Base
@_spi(X) public import Extras

public protocol HasSPIMethod {
  func spiMethod() // expected-note {{requirement 'spiMethod()' declared here}}
}

extension S: HasSPIMethod {} // expected-warning {{cannot use instance method 'spiMethod()' to satisfy a requirement of protocol 'HasSPIMethod' in a public or '@usableFromInline' conformance; it is an SPI imported from 'Extras'}}

/// SPI conformances are only printed in the private module interface, which
/// includes SPI.
@_spi(X)
public protocol SPIHasSPIMethod {
  func spiMethod()
}

@_spi(X)
extension S: SPIHasSPIMethod {}

//--- PublicImport.swift

/// No diagnostics, including no warnings about unused public or package
/// imports.
public import Base
public import Extras

public protocol P {
  func method()
}

extension S: P {}

public struct Local: ProtoWithDefault {}

//--- HiddenType.swift

/// The conformance of a type that clients can't see is not printed in the
/// module interface.
@_implementationOnly import Base // expected-warning {{'@_implementationOnly' is deprecated, use 'internal import' instead}}
@_implementationOnly import Extras // expected-warning {{'@_implementationOnly' is deprecated, use 'internal import' instead}}

public protocol P {
  func method()
}

extension S: P {}

//--- NonResilient.swift

public import Base
internal import Extras // expected-note {{instance method 'method()' imported as 'internal' from 'Extras' here}}

public protocol P {
  func method() // expected-note {{requirement 'method()' declared here}}
}

extension S: P {} // expected-warning {{cannot use instance method 'method()' to satisfy a requirement of protocol 'P' in a public or '@usableFromInline' conformance; 'Extras' was not imported publicly}}
