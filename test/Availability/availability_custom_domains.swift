// RUN: %target-typecheck-verify-swift \
// RUN:  -enable-experimental-feature CustomAvailability \
// RUN:  -define-enabled-availability-domain EnabledDomain \
// RUN:  -define-always-enabled-availability-domain AlwaysEnabledDomain \
// RUN:  -define-disabled-availability-domain DisabledDomain \
// RUN:  -define-dynamic-availability-domain DynamicDomain \
// RUN:  -define-dynamic-versioned-availability-domain VersionedDomain=versioned_domain_is_available

// REQUIRES: swift_feature_CustomAvailability

func alwaysAvailable() { }

@available(EnabledDomain)
func availableInEnabledDomain() { }

@available(AlwaysEnabledDomain)
func availableInAlwaysEnabledDomain() { }

@available(EnabledDomain, unavailable) // expected-note * {{'unavailableInEnabledDomain()' has been explicitly marked unavailable here}}
func unavailableInEnabledDomain() { }

@available(AlwaysEnabledDomain, unavailable) // expected-note * {{'unavailableInAlwaysEnabledDomain()' has been explicitly marked unavailable here}}
func unavailableInAlwaysEnabledDomain() { }

@available(AlwaysEnabledDomain, deprecated)
func deprecatedInAlwaysEnabledDomain() { }

@available(DisabledDomain, unavailable) // expected-note * {{'unavailableInDisabledDomain()' has been explicitly marked unavailable here}}
func unavailableInDisabledDomain() { }

@available(DynamicDomain)
func availableInDynamicDomain() { }

@available(DynamicDomain, deprecated, message: "Use something else")
func deprecatedInDynamicDomain() { }

@available(DynamicDomain, unavailable) // expected-note * {{'unavailableInDynamicDomain()' has been explicitly marked unavailable here}}
func unavailableInDynamicDomain() { }

@available(UnknownDomain) // expected-error {{cannot find availability domain 'UnknownDomain'}}
func availableInUnknownDomain() { }

@available(EnabledDomain)
@available(EnabledDomain)
func availableInEnabledDomainTwice() { }

@available(EnabledDomain)
@available(EnabledDomain, unavailable) // expected-note {{'availableAndUnavailableInEnabledDomain()' has been explicitly marked unavailable here}}
func availableAndUnavailableInEnabledDomain() { }

func testDeployment() { // expected-note 3 {{add '@available' attribute to enclosing global function}}
  alwaysAvailable()
  availableInEnabledDomain() // expected-error {{'availableInEnabledDomain()' is only available in EnabledDomain}}
  // expected-note@-1 {{add 'if #available' version check}}
  availableInAlwaysEnabledDomain()
  unavailableInEnabledDomain() // expected-error {{'unavailableInEnabledDomain()' is unavailable}}
  unavailableInAlwaysEnabledDomain() // expected-error {{'unavailableInAlwaysEnabledDomain()' is unavailable}}
  deprecatedInAlwaysEnabledDomain() // expected-warning {{'deprecatedInAlwaysEnabledDomain()' is deprecated}}
  unavailableInDisabledDomain() // expected-error {{'unavailableInDisabledDomain()' is unavailable}}
  deprecatedInDynamicDomain()
  unavailableInDynamicDomain() // expected-error {{'unavailableInDynamicDomain()' is unavailable}}
  availableInDynamicDomain() // expected-error {{'availableInDynamicDomain()' is only available in DynamicDomain}}
  // expected-note@-1 {{add 'if #available' version check}}
  availableInUnknownDomain()
  availableInEnabledDomainTwice() // expected-error {{'availableInEnabledDomainTwice()' is only available in EnabledDomain}}
  // expected-note@-1 {{add 'if #available' version check}}
  availableAndUnavailableInEnabledDomain() // expected-error {{'availableAndUnavailableInEnabledDomain()' is unavailable}}
}

struct HasAccessorsAvailableInDynamicDomain {
  var getterRestricted: Int {
    @available(DynamicDomain)
    get { 0 }
    set { }
  }

  var setterRestricted: Int {
    get { 0 }
    @available(DynamicDomain)
    set { }
  }
}

func takesInout<T>(_ value: inout T) { }

func testInoutAccessRestrictedByCustomDomain(
  // expected-note@-1 2 {{add '@available' attribute to enclosing global function}}
  _ value: inout HasAccessorsAvailableInDynamicDomain
) {
  takesInout(&value.getterRestricted) // expected-error {{cannot pass as inout because getter for 'getterRestricted' is only available in DynamicDomain}}
  // expected-note@-1 {{add 'if #available' version check}}
  takesInout(&value.setterRestricted) // expected-error {{cannot pass as inout because setter for 'setterRestricted' is only available in DynamicDomain}}
  // expected-note@-1 {{add 'if #available' version check}}
}

// FIXME: [availability] Test @inlinable functions.

func testIfAvailable(_ truthy: Bool) { // expected-note 11 {{add '@available' attribute to enclosing global function}}
  if #available(EnabledDomain) { // expected-note {{enclosing scope here}}
    availableInEnabledDomain()
    availableInAlwaysEnabledDomain()
    unavailableInEnabledDomain() // expected-error {{'unavailableInEnabledDomain()' is unavailable}}
    unavailableInAlwaysEnabledDomain() // expected-error {{'unavailableInAlwaysEnabledDomain()' is unavailable}}
    availableInDynamicDomain() // expected-error {{'availableInDynamicDomain()' is only available in DynamicDomain}}
    // expected-note@-1 {{add 'if #available' version check}}
    unavailableInDynamicDomain() // expected-error {{'unavailableInDynamicDomain()' is unavailable}}

    if #available(DynamicDomain) {
      availableInEnabledDomain()
      unavailableInEnabledDomain() // expected-error {{'unavailableInEnabledDomain()' is unavailable}}
      availableInDynamicDomain()
      unavailableInDynamicDomain() // expected-error {{'unavailableInDynamicDomain()' is unavailable}}
      deprecatedInDynamicDomain() // expected-warning {{'deprecatedInDynamicDomain()' is deprecated: Use something else}}
    } else {
      availableInEnabledDomain()
      unavailableInEnabledDomain() // expected-error {{'unavailableInEnabledDomain()' is unavailable}}
      availableInDynamicDomain() // expected-error {{'availableInDynamicDomain()' is only available in DynamicDomain}}
      // expected-note@-1 {{add 'if #available' version check}}
      unavailableInDynamicDomain()
      deprecatedInDynamicDomain()
    }

    if #available(EnabledDomain) {} // expected-warning {{unnecessary check for 'EnabledDomain'; enclosing scope ensures guard will always be true}}

    if #unavailable(EnabledDomain) { // FIXME: [availability] Diagnose as unreachable
      // Unreachable.
      availableInEnabledDomain()
      unavailableInEnabledDomain() // expected-error {{'unavailableInEnabledDomain()' is unavailable}}
      availableInDynamicDomain() // expected-error {{'availableInDynamicDomain()' is only available in DynamicDomain}}
      // expected-note@-1 {{add 'if #available' version check}}
      unavailableInDynamicDomain() // expected-error {{'unavailableInDynamicDomain()' is unavailable}}
    }
  } else {
    availableInEnabledDomain() // expected-error {{'availableInEnabledDomain()' is only available in EnabledDomain}}
    // expected-note@-1 {{add 'if #available' version check}}
    unavailableInEnabledDomain()
    availableInDynamicDomain() // expected-error {{'availableInDynamicDomain()' is only available in DynamicDomain}}
    // expected-note@-1 {{add 'if #available' version check}}
    unavailableInDynamicDomain() // expected-error {{'unavailableInDynamicDomain()' is unavailable}}
  }

  if #available(EnabledDomain), #available(DynamicDomain) {
    availableInEnabledDomain()
    unavailableInEnabledDomain() // expected-error {{'unavailableInEnabledDomain()' is unavailable}}
    availableInDynamicDomain()
    unavailableInDynamicDomain() // expected-error {{'unavailableInDynamicDomain()' is unavailable}}
    deprecatedInDynamicDomain() // expected-warning {{'deprecatedInDynamicDomain()' is deprecated: Use something else}}
  } else {
    // In this branch, we only know that one of the domains is unavailable,
    // but we don't know which.
    availableInEnabledDomain() // expected-error {{'availableInEnabledDomain()' is only available in EnabledDomain}}
    // expected-note@-1 {{add 'if #available' version check}}
    unavailableInEnabledDomain() // expected-error {{'unavailableInEnabledDomain()' is unavailable}}
    availableInDynamicDomain() // expected-error {{'availableInDynamicDomain()' is only available in DynamicDomain}}
    // expected-note@-1 {{add 'if #available' version check}}
    unavailableInDynamicDomain() // expected-error {{'unavailableInDynamicDomain()' is unavailable}}
    deprecatedInDynamicDomain()
  }

  if #available(EnabledDomain), truthy {
    availableInEnabledDomain()
    unavailableInEnabledDomain() // expected-error {{'unavailableInEnabledDomain()' is unavailable}}
  } else {
    // In this branch, the state of EnabledDomain remains unknown since
    // execution will reach here if "truthy" is false.
    availableInEnabledDomain() // expected-error {{'availableInEnabledDomain()' is only available in EnabledDomain}}
    // expected-note@-1 {{add 'if #available' version check}}
    unavailableInEnabledDomain() // expected-error {{'unavailableInEnabledDomain()' is unavailable}}
  }

  if #unavailable(EnabledDomain) {
    availableInEnabledDomain() // expected-error {{'availableInEnabledDomain()' is only available in EnabledDomain}}
    // expected-note@-1 {{add 'if #available' version check}}
    unavailableInEnabledDomain()
  } else {
    availableInEnabledDomain()
    unavailableInEnabledDomain() // expected-error {{'unavailableInEnabledDomain()' is unavailable}}
  }

  if #unavailable(EnabledDomain), truthy {
    availableInEnabledDomain() // expected-error {{'availableInEnabledDomain()' is only available in EnabledDomain}}
    // expected-note@-1 {{add 'if #available' version check}}
    unavailableInEnabledDomain()
  } else {
    // In this branch, the state of EnabledDomain remains unknown since
    // execution will reach here if "truthy" is false.
    availableInEnabledDomain() // expected-error {{'availableInEnabledDomain()' is only available in EnabledDomain}}
    // expected-note@-1 {{add 'if #available' version check}}
    unavailableInEnabledDomain() // expected-error {{'unavailableInEnabledDomain()' is unavailable}}
  }

  // FIXME: [availability] Support mixed #available and #unavailable.
  if #unavailable(EnabledDomain), #available(DynamicDomain) {
    // expected-error@-1 {{#available and #unavailable cannot be in the same statement}}
  }

  if #available(AlwaysEnabledDomain) {
    availableInAlwaysEnabledDomain()
    unavailableInAlwaysEnabledDomain() // expected-error {{'unavailableInAlwaysEnabledDomain()' is unavailable}}
    deprecatedInAlwaysEnabledDomain() // expected-warning {{'deprecatedInAlwaysEnabledDomain()' is deprecated}}
  } else {
    availableInAlwaysEnabledDomain()
    unavailableInAlwaysEnabledDomain()
    deprecatedInAlwaysEnabledDomain() // expected-warning {{'deprecatedInAlwaysEnabledDomain()' is deprecated}}
  }
}

func testWhileAvailable() { // expected-note {{add '@available' attribute to enclosing global function}}
  while #available(EnabledDomain) { // expected-note {{enclosing scope here}}
    availableInEnabledDomain()
    unavailableInEnabledDomain() // expected-error {{'unavailableInEnabledDomain()' is unavailable}}

    if #available(EnabledDomain) {} // expected-warning {{unnecessary check for 'EnabledDomain'; enclosing scope ensures guard will always be true}}
    if #unavailable(EnabledDomain) {} // FIXME: [availability] Diagnose as unreachable
  }

  while #unavailable(EnabledDomain) {
    availableInEnabledDomain() // expected-error {{'availableInEnabledDomain()' is only available in EnabledDomain}}
    // expected-note@-1 {{add 'if #available' version check}}
    unavailableInEnabledDomain()

    if #available(EnabledDomain) {} // FIXME: [availability] Diagnose as unreachable
    if #unavailable(EnabledDomain) {} // FIXME: [availability] Diagnose as redundant
  }
}

func testGuardAvailable() { // expected-note 3 {{add '@available' attribute to enclosing global function}}
  guard #available(EnabledDomain) else { // expected-note {{enclosing scope here}}
    availableInEnabledDomain() // expected-error {{'availableInEnabledDomain()' is only available in EnabledDomain}}
    // expected-note@-1 {{add 'if #available' version check}}
    unavailableInEnabledDomain()
    availableInDynamicDomain() // expected-error {{'availableInDynamicDomain()' is only available in DynamicDomain}}
    // expected-note@-1 {{add 'if #available' version check}}

    return
  }

  availableInEnabledDomain()
  unavailableInEnabledDomain() // expected-error {{'unavailableInEnabledDomain()' is unavailable}}
  availableInDynamicDomain() // expected-error {{'availableInDynamicDomain()' is only available in DynamicDomain}}
  // expected-note@-1 {{add 'if #available' version check}}

  if #available(EnabledDomain) {} // expected-warning {{unnecessary check for 'EnabledDomain'; enclosing scope ensures guard will always be true}}
  if #unavailable(EnabledDomain) {} // FIXME: [availability] Diagnose as unreachable
}

@available(EnabledDomain)
func testEnabledDomainAvailable() { // expected-note {{add '@available' attribute to enclosing global function}} expected-note {{enclosing scope here}}
  availableInEnabledDomain()
  unavailableInEnabledDomain() // expected-error {{'unavailableInEnabledDomain()' is unavailable}}

  if #available(EnabledDomain) {} // expected-warning {{unnecessary check for 'EnabledDomain'; enclosing scope ensures guard will always be true}}
  if #unavailable(EnabledDomain) {} // FIXME: [availability] Diagnose as unreachable

  alwaysAvailable()
  unavailableInDisabledDomain() // expected-error {{'unavailableInDisabledDomain()' is unavailable}}
  deprecatedInDynamicDomain()
  availableInDynamicDomain() // expected-error {{'availableInDynamicDomain()' is only available in DynamicDomain}}
  // expected-note@-1 {{add 'if #available' version check}}
  availableInUnknownDomain()
}

@available(EnabledDomain, unavailable)
func testEnabledDomainUnavailable() { // expected-note {{add '@available' attribute to enclosing global function}}
  availableInEnabledDomain() // expected-error {{'availableInEnabledDomain()' is only available in EnabledDomain}}
  // expected-note@-1 {{add 'if #available' version check}}
  unavailableInEnabledDomain()

  if #available(EnabledDomain) {} // FIXME: [availability] Diagnose as unreachable
  if #unavailable(EnabledDomain) {} // FIXME: [availability] Diagnose as redundant

  alwaysAvailable()
  unavailableInDisabledDomain() // expected-error {{'unavailableInDisabledDomain()' is unavailable}}
  deprecatedInDynamicDomain()
  availableInDynamicDomain() // expected-error {{'availableInDynamicDomain()' is only available in DynamicDomain}}
  // expected-note@-1 {{add 'if #available' version check}}
  availableInUnknownDomain()
}

@available(AlwaysEnabledDomain)
func testAlwaysEnabledDomainAvailable() {
  availableInAlwaysEnabledDomain()
  unavailableInAlwaysEnabledDomain() // expected-error {{'unavailableInAlwaysEnabledDomain()' is unavailable}}
  deprecatedInAlwaysEnabledDomain() // expected-warning {{'deprecatedInAlwaysEnabledDomain()' is deprecated}}
}

@available(AlwaysEnabledDomain, unavailable)
func testAlwaysEnabledDomainUnavailable() {
  availableInAlwaysEnabledDomain()
  unavailableInAlwaysEnabledDomain()
  deprecatedInAlwaysEnabledDomain() // expected-warning {{'deprecatedInAlwaysEnabledDomain()' is deprecated}}
}

@available(*, unavailable)
func testUniversallyUnavailable() {
  // expected-note@-1 {{add '@available' attribute to enclosing global function}}{{-1:1-1=@available(EnabledDomain)\n}}
  // expected-note@-2 {{add '@available' attribute to enclosing global function}}{{-1:1-1=@available(DynamicDomain)\n}}
  alwaysAvailable()
  availableInEnabledDomain() // expected-error {{'availableInEnabledDomain()' is only available in EnabledDomain}}
  // expected-note@-1 {{add 'if #available' version check}}
  unavailableInEnabledDomain()
  availableInAlwaysEnabledDomain()
  unavailableInAlwaysEnabledDomain()
  deprecatedInAlwaysEnabledDomain() // expected-warning {{'deprecatedInAlwaysEnabledDomain()' is deprecated}}
  unavailableInDisabledDomain()
  deprecatedInDynamicDomain()
  availableInDynamicDomain() // expected-error {{'availableInDynamicDomain()' is only available in DynamicDomain}}
  // expected-note@-1 {{add 'if #available' version check}}
  availableInUnknownDomain()

  if #available(EnabledDomain) {} // FIXME: [availability] Diagnose?
  if #unavailable(EnabledDomain) {} // FIXME: [availability] Diagnose?
}

func testLocalDeclsWithExplicitAvailability() {
  // expected-note@-1 {{add '@available' attribute to enclosing global function}}
  if #available(EnabledDomain) {
    @available(DynamicDomain)
    func restrictedInAnotherDomain() {
      availableInEnabledDomain()
      availableInDynamicDomain()
    }

    restrictedInAnotherDomain() // expected-error {{'restrictedInAnotherDomain()' is only available in DynamicDomain}}
    // expected-note@-1 {{add 'if #available' version check}}

    if #available(DynamicDomain) {
      restrictedInAnotherDomain()
    }

    @available(EnabledDomain)
    func redundantlyRestricted() {
      availableInEnabledDomain()
    }
    redundantlyRestricted()

    @available(EnabledDomain, unavailable)
    func localUnavailableInEnabledDomain() { }
    // expected-note@-2 2 {{'localUnavailableInEnabledDomain()' has been explicitly marked unavailable here}}
    localUnavailableInEnabledDomain() // expected-error {{'localUnavailableInEnabledDomain()' is unavailable}}

    if #unavailable(EnabledDomain) {
      // FIXME: [availability] Should not be diagnosed
      localUnavailableInEnabledDomain() // expected-error {{'localUnavailableInEnabledDomain()' is unavailable}}
    }
  }
}

func testLocalDeclsAfterGuard() { // expected-note 3 {{add '@available' attribute to enclosing global function}}
  useAfterGuard() // expected-error {{'useAfterGuard()' is only available in EnabledDomain}}
  // expected-note@-1 {{add 'if #available' version check}}
  useAfterGuardInDynamicDomain() // expected-error {{'useAfterGuardInDynamicDomain()' is only available in EnabledDomain}}
  // expected-note@-1 {{add 'if #available' version check}}

  guard #available(EnabledDomain) else { return }

  func useAfterGuard() {
    availableInEnabledDomain()
  }
  useAfterGuard()

  @available(DynamicDomain)
  func useAfterGuardInDynamicDomain() {
    availableInDynamicDomain()
  }
  useAfterGuardInDynamicDomain() // expected-error {{'useAfterGuardInDynamicDomain()' is only available in DynamicDomain}}
  // expected-note@-1 {{add 'if #available' version check}}
}


@available(EnabledDomain)
struct EnabledDomainAvailable {
  @available(DynamicDomain)
  func dynamicDomainAvailableMethod() {
    availableInEnabledDomain()
    availableInDynamicDomain()

    alwaysAvailable()
    unavailableInDisabledDomain() // expected-error {{'unavailableInDisabledDomain()' is unavailable}}
  }
}

func testFixIts() {
  // expected-note@-1 {{add '@available' attribute to enclosing global function}}{{1-1=@available(EnabledDomain)\n}}
  availableInEnabledDomain() // expected-error {{'availableInEnabledDomain()' is only available in EnabledDomain}}
  // expected-note@-1 {{add 'if #available' version check}}{{3-29=if #available(EnabledDomain) {\n      availableInEnabledDomain()\n  \} else {\n      // Fallback\n  \}}}
}

struct Container { }

@available(EnabledDomain)
extension Container {
  @available(EnabledDomain)
  func redundantlyAvailableInEnabledDomain() { }

  @available(EnabledDomain, unavailable)
  func unavailableInEnabledDomain() { }
}

protocol OpaqueReturnType { }

@available(EnabledDomain)
struct AvailableOpaqueReturnType: OpaqueReturnType { }

@available(EnabledDomain, unavailable)
struct UnavailableOpaqueReturnType: OpaqueReturnType { }

func testOpaqueReturnType() -> some OpaqueReturnType {
  if #available(EnabledDomain) { // expected-error {{opaque return type cannot depend on EnabledDomain availability}}
    return AvailableOpaqueReturnType()
  } else {
    return UnavailableOpaqueReturnType()
  }
}

protocol HasRequirementInEnabledDomain {
  func alwaysAvailableRequirement()
  // expected-note@-1 3 {{protocol requirement here}}
  // expected-note@-2 {{requirement 'alwaysAvailableRequirement()' declared here}}

  @available(EnabledDomain)
  func availableInEnabledDomain()
  // expected-note@-1 2 {{protocol requirement here}}
  // expected-note@-2 {{requirement 'availableInEnabledDomain()' declared here}}
}

protocol HasAssocTypeRequirementInEnabledDomain {
  associatedtype A // expected-note {{requirement 'A' declared here}}

  @available(EnabledDomain)
  associatedtype B // expected-note {{requirement 'B' declared here}}
}

protocol HasRequirementUnavailableInEnabledDomain {
  @available(EnabledDomain, unavailable) // expected-error {{protocol members can only be marked unavailable in an '@objc' protocol}}
  func unavailableInEnabledDomain()
}

struct ConformsToHasRequirementsInEnabledDomain: HasRequirementInEnabledDomain {
  func alwaysAvailableRequirement() { }
  func availableInEnabledDomain() { }
}

@available(EnabledDomain)
struct ConformsToHasRequirementsInEnabledDomain1: HasRequirementInEnabledDomain {
  func alwaysAvailableRequirement() { }
  func availableInEnabledDomain() { }
}

@available(EnabledDomain, unavailable)
struct ConformsToHasRequirementsInEnabledDomain2: HasRequirementInEnabledDomain {
  func alwaysAvailableRequirement() { }
  func availableInEnabledDomain() { }
}

struct ConformsToHasRequirementsInEnabledDomain3: HasRequirementInEnabledDomain {
  @available(EnabledDomain)
  func alwaysAvailableRequirement() { } // expected-error {{protocol 'HasRequirementInEnabledDomain' requirement 'alwaysAvailableRequirement()' cannot be satisfied by instance method that is only available in EnabledDomain}}
  @available(EnabledDomain)
  func availableInEnabledDomain() { }
}

struct ConformsToHasRequirementsInEnabledDomain4: HasRequirementInEnabledDomain { // expected-error {{type 'ConformsToHasRequirementsInEnabledDomain4' does not conform to protocol 'HasRequirementInEnabledDomain'}}
  @available(EnabledDomain, unavailable)
  func alwaysAvailableRequirement() { } // expected-error {{unavailable instance method 'alwaysAvailableRequirement()' was used to satisfy a requirement of protocol 'HasRequirementInEnabledDomain'}}
  @available(EnabledDomain, unavailable)
  func availableInEnabledDomain() { } // expected-error {{unavailable instance method 'availableInEnabledDomain()' was used to satisfy a requirement of protocol 'HasRequirementInEnabledDomain'}}
}

struct ConformsToHasRequirementsInEnabledDomain5: HasRequirementInEnabledDomain {
  @available(DisabledDomain)
  func alwaysAvailableRequirement() { } // expected-error {{protocol 'HasRequirementInEnabledDomain' requirement 'alwaysAvailableRequirement()' cannot be satisfied by instance method that is only available in DisabledDomain}}
  @available(DisabledDomain)
  func availableInEnabledDomain() { } // expected-error {{protocol 'HasRequirementInEnabledDomain' requirement 'availableInEnabledDomain()' cannot be satisfied by instance method that is only available in DisabledDomain}}
}

struct ConformsToHasRequirementsInEnabledDomain6: HasRequirementInEnabledDomain {
  @available(EnabledDomain)
  @available(DisabledDomain)
  func alwaysAvailableRequirement() { } // expected-error {{protocol 'HasRequirementInEnabledDomain' requirement 'alwaysAvailableRequirement()' cannot be satisfied by instance method that is only available in DisabledDomain}}
  @available(EnabledDomain)
  @available(DisabledDomain)
  func availableInEnabledDomain() { } // expected-error {{protocol 'HasRequirementInEnabledDomain' requirement 'availableInEnabledDomain()' cannot be satisfied by instance method that is only available in DisabledDomain}}
}

struct ConformsToHasAssocTypeRequirementInEnabledDomain: HasAssocTypeRequirementInEnabledDomain {
  struct A { }
  struct B { }
}

struct ConformsToHasAssocTypeRequirementInEnabledDomain1: HasAssocTypeRequirementInEnabledDomain { // expected-error {{type 'ConformsToHasAssocTypeRequirementInEnabledDomain1' does not conform to protocol 'HasAssocTypeRequirementInEnabledDomain'}}
  @available(EnabledDomain)
  struct A { } // expected-error {{protocol 'HasAssocTypeRequirementInEnabledDomain' requirement 'A' cannot be satisfied by struct that is only available in EnabledDomain}}

  @available(EnabledDomain)
  struct B { }
}

struct ConformsToHasAssocTypeRequirementInEnabledDomain2: HasAssocTypeRequirementInEnabledDomain { // expected-error {{type 'ConformsToHasAssocTypeRequirementInEnabledDomain2' does not conform to protocol 'HasAssocTypeRequirementInEnabledDomain'}}
  @available(EnabledDomain, unavailable)
  struct A { } // expected-error {{unavailable struct 'A' was used to satisfy a requirement of protocol 'HasAssocTypeRequirementInEnabledDomain'}}

  @available(EnabledDomain, unavailable)
  struct B { } // expected-error {{unavailable struct 'B' was used to satisfy a requirement of protocol 'HasAssocTypeRequirementInEnabledDomain'}}
}

struct ConformsToHasAssocTypeRequirementInEnabledDomain3: HasAssocTypeRequirementInEnabledDomain {  // expected-error {{type 'ConformsToHasAssocTypeRequirementInEnabledDomain3' does not conform to protocol 'HasAssocTypeRequirementInEnabledDomain'}}
  @available(DisabledDomain)
  struct A { } // expected-error {{protocol 'HasAssocTypeRequirementInEnabledDomain' requirement 'A' cannot be satisfied by struct that is only available in DisabledDomain}}

  @available(DisabledDomain)
  struct B { } // expected-error {{protocol 'HasAssocTypeRequirementInEnabledDomain' requirement 'B' cannot be satisfied by struct that is only available in DisabledDomain}}
}

class Base {
  func alwaysAvailable() { }
  // expected-note@-1 * {{overridden declaration is here}}

  @available(EnabledDomain)
  func availableInEnabledDomain() { }
  // expected-note@-1 * {{overridden declaration is here}}

  @available(EnabledDomain, unavailable)
  func unavailableInEnabledDomain() { }
  // expected-note@-1 * {{overridden declaration is here}}
  // expected-note@-2 * {{'unavailableInEnabledDomain()' has been explicitly marked unavailable here}}
}

class Derived1: Base {
  override func alwaysAvailable() { }

  override func availableInEnabledDomain() { }

  override func unavailableInEnabledDomain() { } // expected-error {{cannot override 'unavailableInEnabledDomain' which has been marked unavailable}}
  // expected-note@-1 {{remove 'override' modifier to declare a new 'unavailableInEnabledDomain'}}
}

class Derived2: Base {
  @available(EnabledDomain)
  override func alwaysAvailable() { } // expected-error {{overriding 'alwaysAvailable' must be as available as declaration it overrides}}

  @available(EnabledDomain)
  override func availableInEnabledDomain() { }

  @available(EnabledDomain)
  override func unavailableInEnabledDomain() { } // expected-error {{overriding 'unavailableInEnabledDomain' must be as available as declaration it overrides}}
}

@available(EnabledDomain)
class Derived3: Base {
  override func alwaysAvailable() { }

  override func availableInEnabledDomain() { }

  override func unavailableInEnabledDomain() { } // expected-error {{cannot override 'unavailableInEnabledDomain' which has been marked unavailable}}
  // expected-note@-1 {{remove 'override' modifier to declare a new 'unavailableInEnabledDomain'}}
}

@available(EnabledDomain)
class Derived4: Base {
  @available(EnabledDomain)
  override func alwaysAvailable() { }

  @available(EnabledDomain)
  override func availableInEnabledDomain() { }

  @available(EnabledDomain)
  override func unavailableInEnabledDomain() { } // expected-error {{overriding 'unavailableInEnabledDomain' must be as available as declaration it overrides}}
}

class Derived5: Base {
  @available(DisabledDomain)
  override func alwaysAvailable() { } // expected-error {{overriding 'alwaysAvailable' must be as available as declaration it overrides}}

  @available(DisabledDomain)
  override func availableInEnabledDomain() { } // expected-error {{overriding 'availableInEnabledDomain' must be as available as declaration it overrides}}

  @available(DisabledDomain)
  override func unavailableInEnabledDomain() { } // expected-error {{overriding 'unavailableInEnabledDomain' must be as available as declaration it overrides}}
}

@available(DisabledDomain)
class Derived6: Base {
  override func alwaysAvailable() { }

  override func availableInEnabledDomain() { }

  override func unavailableInEnabledDomain() { } // expected-error {{cannot override 'unavailableInEnabledDomain' which has been marked unavailable}}
  // expected-note@-1 {{remove 'override' modifier to declare a new 'unavailableInEnabledDomain'}}
}

@available(DisabledDomain)
class Derived7: Base {
  @available(DisabledDomain)
  override func alwaysAvailable() { }

  @available(DisabledDomain)
  override func availableInEnabledDomain() { }

  @available(DisabledDomain)
  override func unavailableInEnabledDomain() { } // expected-error {{cannot override 'unavailableInEnabledDomain' which has been marked unavailable}}
  // expected-note@-1 {{remove 'override' modifier to declare a new 'unavailableInEnabledDomain'}}
}

class Derived8: Base {
  @available(EnabledDomain, unavailable)
  override func alwaysAvailable() { } // expected-error {{cannot override 'alwaysAvailable' with a declaration that is marked unavailable}}

  @available(EnabledDomain, unavailable)
  override func availableInEnabledDomain() { } // expected-error {{cannot override 'availableInEnabledDomain' with a declaration that is marked unavailable}}

  @available(EnabledDomain, unavailable)
  override func unavailableInEnabledDomain() { }
}

@available(EnabledDomain, unavailable)
class Derived9: Base {
  override func alwaysAvailable() { }

  override func availableInEnabledDomain() { }

  override func unavailableInEnabledDomain() { }
}

@available(EnabledDomain, unavailable)
class Derived10: Base {
  @available(EnabledDomain, unavailable)
  override func alwaysAvailable() { }

  @available(EnabledDomain, unavailable)
  override func availableInEnabledDomain() { }

  @available(EnabledDomain, unavailable)
  override func unavailableInEnabledDomain() { }
}

@available(EnabledDomain, unavailable)
class Derived11: Base {
  @available(EnabledDomain)
  override func alwaysAvailable() { } // expected-error {{overriding 'alwaysAvailable' must be as available as declaration it overrides}}

  @available(EnabledDomain)
  override func availableInEnabledDomain() { } // expected-error {{overriding 'availableInEnabledDomain' must be as available as declaration it overrides}}

  @available(EnabledDomain)
  override func unavailableInEnabledDomain() { } // expected-error {{overriding 'unavailableInEnabledDomain' must be as available as declaration it overrides}}
}

@available(EnabledDomain)
class BaseAvailableInEnabledDomain { }

class DerivedMoreAvailable: BaseAvailableInEnabledDomain { // expected-error {{'BaseAvailableInEnabledDomain' is only available in EnabledDomain}}
  // expected-note@-1 {{add '@available' attribute to enclosing class}}
}

@available(EnabledDomain)
class DerivedAsAvailable: BaseAvailableInEnabledDomain { }

@available(EnabledDomain)
@available(DisabledDomain)
class DerivedAsAvailable2: BaseAvailableInEnabledDomain { }

@available(DisabledDomain)
class DerivedLessAvailable: BaseAvailableInEnabledDomain { // expected-error {{'BaseAvailableInEnabledDomain' is only available in EnabledDomain}}
  // expected-note@-1 {{add '@available' attribute to enclosing class}}
}

@available(EnabledDomain, unavailable)
class DerivedUnavailable: BaseAvailableInEnabledDomain { } // expected-error {{'BaseAvailableInEnabledDomain' is only available in EnabledDomain}}

@available(DisabledDomain, unavailable)
class DerivedUnavailable2: BaseAvailableInEnabledDomain { } // expected-error {{'BaseAvailableInEnabledDomain' is only available in EnabledDomain}}
// expected-note@-1 {{add '@available' attribute to enclosing class}}

@available(EnabledDomain)
@available(DisabledDomain, unavailable)
class DerivedUnavailable3: BaseAvailableInEnabledDomain { }

@available(EnabledDomain)
protocol ProtoAvailableInEnabledDomain { }

@available(EnabledDomain, unavailable) // expected-note * {{'ProtoUnavailableInEnabledDomain' has been explicitly marked unavailable here}}
protocol ProtoUnavailableInEnabledDomain { }

@available(AlwaysEnabledDomain)
protocol ProtoAvailableInAlwaysEnabledDomain { }

@available(AlwaysEnabledDomain, unavailable) // expected-note * {{'ProtoUnavailableInAlwaysEnabledDomain' has been explicitly marked unavailable here}}
protocol ProtoUnavailableInAlwaysEnabledDomain { }

struct ConformsMoreAvailable: ProtoAvailableInEnabledDomain { // expected-error {{'ProtoAvailableInEnabledDomain' is only available in EnabledDomain}}
  // expected-note@-1 {{add '@available' attribute to enclosing struct}}
}

struct ConformsMoreAvailableInExtension { }

// expected-note@+2 {{add '@available' attribute to enclosing extension}}
// expected-error@+1 {{'ProtoAvailableInEnabledDomain' is only available in EnabledDomain}}
extension ConformsMoreAvailableInExtension: ProtoAvailableInEnabledDomain { }

@available(EnabledDomain)
struct ConformsAsAvailable: ProtoAvailableInEnabledDomain { }

struct ConformsAsAvailableInExtension { }

@available(EnabledDomain)
extension ConformsAsAvailableInExtension: ProtoAvailableInEnabledDomain { }

@available(DisabledDomain)
struct ConformsLessAvailable: ProtoAvailableInEnabledDomain { // expected-error {{'ProtoAvailableInEnabledDomain' is only available in EnabledDomain}}
  // expected-note@-1 {{add '@available' attribute to enclosing struct}}
}

@available(EnabledDomain, unavailable)
struct ConformsUnavailable: ProtoAvailableInEnabledDomain { } // expected-error {{'ProtoAvailableInEnabledDomain' is only available in EnabledDomain}}

struct ConformsToUnavailableProto: ProtoUnavailableInEnabledDomain { } // expected-error {{'ProtoUnavailableInEnabledDomain' is unavailable}}

@available(EnabledDomain, unavailable)
struct ConformsToUnavailableProtoWhenUnavailable: ProtoUnavailableInEnabledDomain { }

struct ConformsToAlwaysEnabledProto: ProtoAvailableInAlwaysEnabledDomain { }

struct ConformsToUnavailableAlwaysEnabledProto: ProtoUnavailableInAlwaysEnabledDomain { } // expected-error {{'ProtoUnavailableInAlwaysEnabledDomain' is unavailable}}

@available(AlwaysEnabledDomain, unavailable)
struct ConformsToUnavailableAlwaysEnabledProtoWhenUnavailable: ProtoUnavailableInAlwaysEnabledDomain { }

// A conformance is allowed to be introduced in a later OS version than the
// conforming type, but that exception must not hide a restriction that comes
// from a custom domain.
@available(macOS 99, iOS 99, tvOS 99, watchOS 99, visionOS 99, *)
protocol ProtoAvailableInFutureOS { }

struct ConformsToProtoAvailableInFutureOS: ProtoAvailableInFutureOS { }

@available(macOS 99, iOS 99, tvOS 99, watchOS 99, visionOS 99, *)
@available(EnabledDomain)
protocol ProtoAvailableInFutureOSAndEnabledDomain { }

@available(EnabledDomain)
@available(macOS 99, iOS 99, tvOS 99, watchOS 99, visionOS 99, *)
protocol ProtoAvailableInEnabledDomainAndFutureOS { }

struct ConformsToProtoAvailableInFutureOSAndEnabledDomain: ProtoAvailableInFutureOSAndEnabledDomain { // expected-error {{'ProtoAvailableInFutureOSAndEnabledDomain' is only available in EnabledDomain}}
  // expected-note@-1 {{add '@available' attribute to enclosing struct}}
}

struct ConformsToProtoAvailableInEnabledDomainAndFutureOS: ProtoAvailableInEnabledDomainAndFutureOS { // expected-error {{'ProtoAvailableInEnabledDomainAndFutureOS' is only available in EnabledDomain}}
  // expected-note@-1 {{add '@available' attribute to enclosing struct}}
}


// Protocol conformance availability.
protocol P { }

struct ConformsToPInEnabledDomain { }

@available(EnabledDomain)
extension ConformsToPInEnabledDomain: P { }

struct ConformsToPInAlwaysEnabledDomain { }

@available(AlwaysEnabledDomain)
extension ConformsToPInAlwaysEnabledDomain: P { }

struct ConformsToPInDisabledDomain { }

@available(DisabledDomain)
extension ConformsToPInDisabledDomain: P { }

struct ConformsToPUnavailableInEnabledDomain { }

@available(EnabledDomain, unavailable) // expected-note {{conformance of 'ConformsToPUnavailableInEnabledDomain' to 'P' has been explicitly marked unavailable here}}
extension ConformsToPUnavailableInEnabledDomain: P { }

func acceptP<T: P>(_: T.Type) { }

func testP() { // expected-note 2{{add '@available' attribute to enclosing global function}}
  acceptP(ConformsToPInEnabledDomain.self) // expected-error {{conformance of 'ConformsToPInEnabledDomain' to 'P' is only available in EnabledDomain}}
  // expected-note@-1 {{add 'if #available' version check}}
  acceptP(ConformsToPInAlwaysEnabledDomain.self) // okay
  acceptP(ConformsToPInDisabledDomain.self) // expected-error {{conformance of 'ConformsToPInDisabledDomain' to 'P' is only available in DisabledDomain}}
  // expected-note@-1 {{add 'if #available' version check}}
  acceptP(ConformsToPUnavailableInEnabledDomain.self) // expected-error {{conformance of 'ConformsToPUnavailableInEnabledDomain' to 'P' is unavailable}}
}

enum E {
  case unrestricted

  @available(DynamicDomain)
  case onlyInDynamic

  @available(DynamicDomain)
  case alsoInDynamic

  @available(DisabledDomain, unavailable)
  case unavailableInDisabled
}

func testSwitch(e: E) { // expected-note 4 {{add '@available' attribute to enclosing global function}}
  switch e {
  case .unrestricted:
    availableInDynamicDomain() // expected-error {{'availableInDynamicDomain()' is only available in DynamicDomain}}
      // expected-note@-1 {{add 'if #available' version check}}
    unavailableInDisabledDomain() // expected-error {{'unavailableInDisabledDomain()' is unavailable}}
  case .onlyInDynamic:
    availableInDynamicDomain()
  case .alsoInDynamic:
    availableInDynamicDomain()
  case .unavailableInDisabled:
    unavailableInDisabledDomain()
  }

  // Matching elements that share the same availability allows refinement.
  switch e {
  case .onlyInDynamic, .alsoInDynamic:
    availableInDynamicDomain()
  default:
    break
  }

  // Matching elements with differing availability suppresses refinement.
  switch e {
  case .unrestricted, .onlyInDynamic:
    availableInDynamicDomain() // expected-error {{'availableInDynamicDomain()' is only available in DynamicDomain}}
      // expected-note@-1 {{add 'if #available' version check}}
  default:
    break
  }

  // Each element of a tuple pattern must match, so the enum element pattern
  // refines the body.
  let x = 1
  switch (e, x) {
  case (.onlyInDynamic, 1):
    availableInDynamicDomain()
  default:
    break
  }

  // Fall-through statements suppress refinement.
  switch e {
  case .unrestricted:
    fallthrough
  case .onlyInDynamic:
    availableInDynamicDomain() // expected-error {{'availableInDynamicDomain()' is only available in DynamicDomain}}
      // expected-note@-1 {{add 'if #available' version check}}
  default:
    break
  }

  // FIXME: [availability] Refinement could be supported here.
  switch e {
  case .onlyInDynamic:
    fallthrough
  case .alsoInDynamic:
    availableInDynamicDomain() // expected-error {{'availableInDynamicDomain()' is only available in DynamicDomain}}
      // expected-note@-1 {{add 'if #available' version check}}
  default:
    break
  }
}

// Refinement also applies when matching through an optional.
func testSwitchOptional(e: E?) { // expected-note 2 {{add '@available' attribute to enclosing global function}}
  switch e {
  case .unrestricted:
    availableInDynamicDomain() // expected-error {{'availableInDynamicDomain()' is only available in DynamicDomain}}
      // expected-note@-1 {{add 'if #available' version check}}
  case .onlyInDynamic:
    availableInDynamicDomain()
  case .some(.alsoInDynamic):
    availableInDynamicDomain()
  case .unavailableInDisabled?:
    unavailableInDisabledDomain()
  case nil:
    availableInDynamicDomain() // expected-error {{'availableInDynamicDomain()' is only available in DynamicDomain}}
      // expected-note@-1 {{add 'if #available' version check}}
  }
}

// Refinement also applies inside `switch` expressions.
@available(DynamicDomain)
func getDynamicDomainValue() -> Int { 0 }

func testSwitchExpr(e: E) -> Int { // expected-note 2 {{add '@available' attribute to enclosing global function}}
  return switch e {
  case .unrestricted:
    getDynamicDomainValue() // expected-error {{'getDynamicDomainValue()' is only available in DynamicDomain}}
    // expected-note@-1 {{add 'if #available' version check}}
  case .onlyInDynamic, .alsoInDynamic:
    // FIXME: https://github.com/swiftlang/swift/issues/89721
    getDynamicDomainValue() // expected-error {{'getDynamicDomainValue()' is only available in DynamicDomain}}
    // expected-note@-1 {{add 'if #available' version check}}
  default:
    0
  }
}

struct HasPropertiesWithAvailabilityRestrictions {
  @available(DynamicDomain) // expected-error {{stored properties cannot be marked potentially unavailable with '@available'}}
  var potentiallyUnavailable: Int = 0

  @available(DynamicDomain, unavailable) // expected-error {{stored properties cannot be marked unavailable with '@available'}}
  var unavailable: Int = 0

  @available(DynamicDomain) // OK
  var potentiallyUnavailableComputed: Int {
    get { 0 }
    set { _ = newValue }
  }

  @available(DynamicDomain, unavailable) // OK
  var unavailableComputed: Int {
    get { 0 }
    set { _ = newValue }
  }

  @available(DynamicDomain) // expected-error {{computed property with initial value cannot be marked potentially unavailable with '@available'}}
  public var potentiallyUnavailableComputedWithInitialValue: Int? {
    init { _ = newValue }
    get { 0 }
  }

  @available(DynamicDomain, unavailable) // expected-error {{computed property with initial value cannot be marked unavailable with '@available'}}
  public var unavailableComputedWithInitialValue: Int? {
    init { _ = newValue }
    get { 0 }
  }

  init() { fatalError() } // To suppress memberwise initializer
}

enum HasAssociatedValueCasesWithAvailabilityRestrictions {
  @available(DynamicDomain) // expected-error {{enum cases with associated values cannot be marked potentially unavailable with '@available'}}
  case potentiallyUnavailable(Int)

  // FIXME: [availability] This should be rejected
  @available(DynamicDomain, unavailable)
  case unavailable(Int)
}

// MARK: - Versioned domains

@available(VersionedDomain 1.0)
func availableInVersionedDomain1() { }

@available(VersionedDomain 2.0)
func availableInVersionedDomain2() { }

@available(VersionedDomain, introduced: 1.0, deprecated: 2.0)
func deprecatedInVersionedDomain2() { }

@available(VersionedDomain, introduced: 1.0, obsoleted: 2.0) // expected-note 2 {{'obsoletedInVersionedDomain2()' was obsoleted in VersionedDomain 2.0}}
func obsoletedInVersionedDomain2() { }

@available(VersionedDomain, unavailable) // expected-note {{'unavailableInVersionedDomain()' has been explicitly marked unavailable here}}
func unavailableInVersionedDomain() { }

func testVersionedDomain() { // expected-note 5 {{add '@available' attribute to enclosing global function}}
  availableInVersionedDomain1() // expected-error {{'availableInVersionedDomain1()' is only available in VersionedDomain 1.0 or newer}}
  // expected-note@-1 {{add 'if #available' version check}}
  unavailableInVersionedDomain() // expected-error {{'unavailableInVersionedDomain()' is unavailable}}

  if #available(VersionedDomain 1.0) { // expected-note 2 {{enclosing scope here}}
    availableInVersionedDomain1()
    availableInVersionedDomain2() // expected-error {{'availableInVersionedDomain2()' is only available in VersionedDomain 2.0 or newer}}
    // expected-note@-1 {{add 'if #available' version check}}
    deprecatedInVersionedDomain2()
    obsoletedInVersionedDomain2()

    if #available(VersionedDomain 2.0) {
      availableInVersionedDomain1()
      availableInVersionedDomain2()
      deprecatedInVersionedDomain2() // expected-warning {{'deprecatedInVersionedDomain2()' is deprecated}}
      obsoletedInVersionedDomain2() // expected-error {{'obsoletedInVersionedDomain2()' is unavailable}}
    } else {
      availableInVersionedDomain1()
      availableInVersionedDomain2() // expected-error {{'availableInVersionedDomain2()' is only available in VersionedDomain 2.0 or newer}}
      // expected-note@-1 {{add 'if #available' version check}}
    }

    if #available(VersionedDomain 1.0) {} // expected-warning {{unnecessary check for 'VersionedDomain'; enclosing scope ensures guard will always be true}}
    if #available(VersionedDomain 0.5) {} // expected-warning {{unnecessary check for 'VersionedDomain'; enclosing scope ensures guard will always be true}}
  } else {
    availableInVersionedDomain1() // expected-error {{'availableInVersionedDomain1()' is only available in VersionedDomain 1.0 or newer}}
    // expected-note@-1 {{add 'if #available' version check}}
  }

  if #unavailable(VersionedDomain 2.0) {
    availableInVersionedDomain2() // expected-error {{'availableInVersionedDomain2()' is only available in VersionedDomain 2.0 or newer}}
    // expected-note@-1 {{add 'if #available' version check}}
  } else {
    availableInVersionedDomain2()
  }

  guard #available(VersionedDomain 2.0) else { return }
  availableInVersionedDomain2()
}

@available(VersionedDomain 2.0)
func testAvailableInVersionedDomain2() { // expected-note {{enclosing scope here}}
  availableInVersionedDomain1()
  availableInVersionedDomain2()
  deprecatedInVersionedDomain2() // expected-warning {{'deprecatedInVersionedDomain2()' is deprecated}}
  obsoletedInVersionedDomain2() // expected-error {{'obsoletedInVersionedDomain2()' is unavailable}}

  if #available(VersionedDomain 1.0) {} // expected-warning {{unnecessary check for 'VersionedDomain'; enclosing scope ensures guard will always be true}}
}

func testVersionedDomainFixIts() {
  // expected-note@-1 {{add '@available' attribute to enclosing global function}}{{1-1=@available(VersionedDomain 2.0)\n}}
  availableInVersionedDomain2() // expected-error {{'availableInVersionedDomain2()' is only available in VersionedDomain 2.0 or newer}}
  // expected-note@-1 {{add 'if #available' version check}}{{3-32=if #available(VersionedDomain 2.0) {\n      availableInVersionedDomain2()\n  \} else {\n      // Fallback on earlier versions\n  \}}}
}
