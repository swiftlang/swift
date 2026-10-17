# Diagnostic groups

<!-- This file is auto-generated via `swift swift/utils/generate-doc-index.swift` -->

Detailed explanations for various compiler diagnostics.


## Overview

Diagnostic groups collect some number of diagnostics together under a common group name. This allows
for extra documentation to help explain relevant language concepts, as well as the ability to
control the behavior of warnings in a more precise manner (when that group contains warnings):
- `-Werror <group>` - upgrades warnings in the specified group to errors
- `-Wwarning <group>` - indicates that warnings in the specified group should remain warnings, even
  if they were previously upgraded to errors

As a concrete example, to upgrade deprecated declaration warnings to errors:
```sh
-Werror DeprecatedDeclaration
```

Or upgrade all warnings except deprecated declaration to errors:
```sh
-warnings-as-errors -Wwarning DeprecatedDeclaration
```

## Groups with warnings
- <doc:add-preconcurrency-import>
- <doc:always-available-domain>
- <doc:trailing-closure-matching>
- <doc:c-implementation-visibility>
- <doc:compilation-caching>
- <doc:string-interpolation-conformance>
- <doc:deprecated-declaration>
- <doc:implementation-only-deprecated>
- <doc:dynamic-exclusivity>
- <doc:embedded-restrictions>
- <doc:non-embedded-module-skipped>
- <doc:existential-type>
- <doc:explicit-sendable-annotations>
- <doc:preconcurrency-import>
- <doc:foreign-reference-type>
- <doc:heap-allocation>
- <doc:return-type-implicit-copy>
- <doc:implicit-force-unwrap>
- <doc:implicit-strong-capture>
- <doc:clang-declaration-import>
- <doc:inconsistent-import-access>
- <doc:isolated-conformances>
- <doc:error-in-future-swift-version>
- <doc:old-suppressed-associatedtypes>
- <doc:canimport-missing-module>
- <doc:module-version-missing>
- <doc:module-self-import>
- <doc:oslog>
- <doc:option-obsoleted-by-module-selectors>
- <doc:unstable-global-actor-shared>
- <doc:prefix-mapped-file-path>
- <doc:public-import-of-project-internal-module>
- <doc:result-builder-methods>
- <doc:spi-import-ignored>
- <doc:semantic-copies>
- <doc:strict-language-features>
- <doc:strict-memory-safety>
- <doc:unavailable-sendable-conformance>
- <doc:unknown-warning-group>
- <doc:unnecessary-effect-marker>
- <doc:unnecessary-unsafe>
- <doc:unsupported-scoped-import>
- <doc:untyped-throws>
- <doc:unused-attribute-outside-abi>
- <doc:unused-import-access>
- <doc:no-use-throwing-unstructured-task>
- <doc:no-usage>
- <doc:use-any-apple-os-availability>
- <doc:useless-availability-check>
- <doc:useless-conditional-statement>
- <doc:variable-never-mutated>


## Topics
- <doc:dynamic-callable-requirements>
- <doc:add-preconcurrency-import>
- <doc:always-available-domain>
- <doc:always-unsafe>
- <doc:trailing-closure-matching>
- <doc:c-implementation-visibility>
- <doc:actor-isolated-mutating-async>
- <doc:actor-isolated-call>
- <doc:sendable-closure-captures>
- <doc:compilation-caching>
- <doc:string-interpolation-conformance>
- <doc:conversion-from-isolated-any-to-synchronous>
- <doc:region-isolation-cross-isolation-data-race>
- <doc:deprecated-declaration>
- <doc:implementation-only-deprecated>
- <doc:dynamic-exclusivity>
- <doc:embedded-restrictions>
- <doc:non-embedded-module-skipped>
- <doc:existential-type>
- <doc:explicit-sendable-annotations>
- <doc:preconcurrency-import>
- <doc:foreign-reference-type>
- <doc:getting-non-sendable-values-out-of-actors>
- <doc:heap-allocation>
- <doc:return-type-implicit-copy>
- <doc:implicit-force-unwrap>
- <doc:implicit-strong-capture>
- <doc:clang-declaration-import>
- <doc:inconsistent-import-access>
- <doc:isolated-conformances>
- <doc:error-in-future-swift-version>
- <doc:old-suppressed-associatedtypes>
- <doc:canimport-missing-module>
- <doc:missing-module-on-known-paths>
- <doc:module-version-missing>
- <doc:module-not-testable>
- <doc:module-self-import>
- <doc:multiple-inheritance>
- <doc:mutable-nonescaping-function>
- <doc:nominal-types>
- <doc:non-sendable-types-and-objective-c-interoperability>
- <doc:non-sendable-values-in-async-conformances-and-overrides>
- <doc:oslog>
- <doc:option-obsoleted-by-module-selectors>
- <doc:exclusivity-violation>
- <doc:performance-hints>
- <doc:unstable-global-actor-shared>
- <doc:prefix-mapped-file-path>
- <doc:property-wrapper-requirements>
- <doc:conformance-isolation>
- <doc:protocol-type-non-conformance>
- <doc:public-import-of-project-internal-module>
- <doc:region-isolation-isolation-history>
- <doc:result-builder-methods>
- <doc:spi-import-ignored>
- <doc:semantic-copies>
- <doc:sendable-metatypes>
- <doc:sending-closure-risks-data-race>
- <doc:sending-risks-data-race>
- <doc:strict-language-features>
- <doc:strict-memory-safety>
- <doc:temporary-pointers>
- <doc:non-sendable-superclass>
- <doc:unavailable-sendable-conformance>
- <doc:unavailable-override>
- <doc:opaque-type-inference>
- <doc:region-isolation-unknown-pattern>
- <doc:unknown-warning-group>
- <doc:unnecessary-effect-marker>
- <doc:unnecessary-unsafe>
- <doc:availability-unrecognized-name>
- <doc:mutable-global-variable>
- <doc:unsupported-scoped-import>
- <doc:untyped-throws>
- <doc:unused-attribute-outside-abi>
- <doc:unused-import-access>
- <doc:no-use-throwing-unstructured-task>
- <doc:no-usage>
- <doc:use-any-apple-os-availability>
- <doc:useless-availability-check>
- <doc:useless-conditional-statement>
- <doc:existential-member-access-limitations>
- <doc:variable-never-mutated>
- <doc:witness-from-hidden-import>
