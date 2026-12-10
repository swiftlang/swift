// RUN: %empty-directory(%t)
// RUN: %swift -emit-module -parse-stdlib -target arm64-apple-xros1.0 -sdk %S/../../../../attr/Inputs/XROS1.1.sdk %s -module-name Inferred -emit-module-path %t/Inferred.swiftmodule
// RUN: %swift-symbolgraph-extract -module-name Inferred -I %t -target arm64-apple-xros1.0 -sdk %S/../../../../attr/Inputs/XROS1.1.sdk -active-platform-availability-only -pretty-print -output-dir %t
// RUN: %FileCheck %s --input-file %t/Inferred.symbols.json --check-prefix=CLAMPED
// RUN: %FileCheck %s --input-file %t/Inferred.symbols.json --check-prefix=MAPPED
// RUN: %FileCheck %s --input-file %t/Inferred.symbols.json --check-prefix=DEPRECATED
// RUN: %FileCheck %s --input-file %t/Inferred.symbols.json --check-prefix=EXPLICIT
// RUN: %FileCheck %s --input-file %t/Inferred.symbols.json --check-prefix=INHERITED

// REQUIRES: OS=macosx

// iOS versions before visionOS existed map to visionOS 1.0.
// CLAMPED-LABEL: "precise": "s:8Inferred7ClampedV",
// CLAMPED: "availability": [
// CLAMPED-NEXT:   {
// CLAMPED-NEXT:     "domain": "iOS",
// CLAMPED-NEXT:     "introduced": {
// CLAMPED-NEXT:       "major": 13,
// CLAMPED-NEXT:       "minor": 0
// CLAMPED-NEXT:     }
// CLAMPED-NEXT:   },
// CLAMPED-NEXT:   {
// CLAMPED-NEXT:     "domain": "visionOS",
// CLAMPED-NEXT:     "introduced": {
// CLAMPED-NEXT:       "major": 1,
// CLAMPED-NEXT:       "minor": 0
// CLAMPED-NEXT:     }
// CLAMPED-NEXT:   }
// CLAMPED-NEXT: ]
@available(iOS 13.0, *)
public struct Clamped {}

// MAPPED-LABEL: "precise": "s:8Inferred6MappedV",
// MAPPED: "availability": [
// MAPPED-NEXT:   {
// MAPPED-NEXT:     "domain": "iOS",
// MAPPED-NEXT:     "introduced": {
// MAPPED-NEXT:       "major": 17,
// MAPPED-NEXT:       "minor": 4
// MAPPED-NEXT:     }
// MAPPED-NEXT:   },
// MAPPED-NEXT:   {
// MAPPED-NEXT:     "domain": "visionOS",
// MAPPED-NEXT:     "introduced": {
// MAPPED-NEXT:       "major": 1,
// MAPPED-NEXT:       "minor": 1
// MAPPED-NEXT:     }
// MAPPED-NEXT:   }
// MAPPED-NEXT: ]
@available(iOS 17.4, *)
public struct Mapped {}

// DEPRECATED-LABEL: "precise": "s:8Inferred10DeprecatedV",
// DEPRECATED: "availability": [
// DEPRECATED-NEXT:   {
// DEPRECATED-NEXT:     "domain": "iOS",
// DEPRECATED-NEXT:     "introduced": {
// DEPRECATED-NEXT:       "major": 13,
// DEPRECATED-NEXT:       "minor": 0
// DEPRECATED-NEXT:     },
// DEPRECATED-NEXT:     "deprecated": {
// DEPRECATED-NEXT:       "major": 17,
// DEPRECATED-NEXT:       "minor": 4
// DEPRECATED-NEXT:     },
// DEPRECATED-NEXT:     "message": "Use Mapped instead."
// DEPRECATED-NEXT:   },
// DEPRECATED-NEXT:   {
// DEPRECATED-NEXT:     "domain": "visionOS",
// DEPRECATED-NEXT:     "introduced": {
// DEPRECATED-NEXT:       "major": 1,
// DEPRECATED-NEXT:       "minor": 0
// DEPRECATED-NEXT:     },
// DEPRECATED-NEXT:     "deprecated": {
// DEPRECATED-NEXT:       "major": 1,
// DEPRECATED-NEXT:       "minor": 1
// DEPRECATED-NEXT:     },
// DEPRECATED-NEXT:     "message": "Use Mapped instead."
// DEPRECATED-NEXT:   }
// DEPRECATED-NEXT: ]
@available(iOS, introduced: 13.0, deprecated: 17.4, message: "Use Mapped instead.")
public struct Deprecated {}

// Explicit visionOS availability takes precedence over the iOS availability.
// EXPLICIT-LABEL: "precise": "s:8Inferred8ExplicitV",
// EXPLICIT: "availability": [
// EXPLICIT-NEXT:   {
// EXPLICIT-NEXT:     "domain": "iOS",
// EXPLICIT-NEXT:     "introduced": {
// EXPLICIT-NEXT:       "major": 13,
// EXPLICIT-NEXT:       "minor": 0
// EXPLICIT-NEXT:     }
// EXPLICIT-NEXT:   },
// EXPLICIT-NEXT:   {
// EXPLICIT-NEXT:     "domain": "visionOS",
// EXPLICIT-NEXT:     "introduced": {
// EXPLICIT-NEXT:       "major": 1,
// EXPLICIT-NEXT:       "minor": 1
// EXPLICIT-NEXT:     }
// EXPLICIT-NEXT:   }
// EXPLICIT-NEXT: ]
@available(iOS 13.0, visionOS 1.1, *)
public struct Explicit {}

// Availability inherited from the parent context is also inferred for visionOS.
@available(iOS 13.0, *)
public struct Outer {
  // INHERITED-LABEL: "precise": "s:8Inferred5OuterV6memberyyF",
  // INHERITED: "availability": [
  // INHERITED-NEXT:   {
  // INHERITED-NEXT:     "domain": "iOS",
  // INHERITED-NEXT:     "introduced": {
  // INHERITED-NEXT:       "major": 13,
  // INHERITED-NEXT:       "minor": 0
  // INHERITED-NEXT:     }
  // INHERITED-NEXT:   },
  // INHERITED-NEXT:   {
  // INHERITED-NEXT:     "domain": "visionOS",
  // INHERITED-NEXT:     "introduced": {
  // INHERITED-NEXT:       "major": 1,
  // INHERITED-NEXT:       "minor": 0
  // INHERITED-NEXT:     }
  // INHERITED-NEXT:   }
  // INHERITED-NEXT: ]
  public func member() {}
}
