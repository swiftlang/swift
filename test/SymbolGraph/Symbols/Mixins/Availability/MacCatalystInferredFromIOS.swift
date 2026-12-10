// RUN: %empty-directory(%t)
// RUN: %swift -emit-module -parse-stdlib -target %target-cpu-apple-ios13.1-macabi %s -module-name Inferred -emit-module-path %t/Inferred.swiftmodule
// RUN: %swift-symbolgraph-extract -module-name Inferred -I %t -target %target-cpu-apple-ios13.1-macabi -active-platform-availability-only -pretty-print -output-dir %t
// RUN: %FileCheck %s --input-file %t/Inferred.symbols.json --check-prefix=CLAMPED
// RUN: %FileCheck %s --input-file %t/Inferred.symbols.json --check-prefix=UNCLAMPED
// RUN: %FileCheck %s --input-file %t/Inferred.symbols.json --check-prefix=DEPRECATED
// RUN: %FileCheck %s --input-file %t/Inferred.symbols.json --check-prefix=EXPLICIT
// RUN: %FileCheck %s --input-file %t/Inferred.symbols.json --check-prefix=INHERITED

// REQUIRES: OS=macosx

// iOS versions before Mac Catalyst existed are clamped to Mac Catalyst 13.1.
// CLAMPED-LABEL: "precise": "s:8Inferred7ClampedV",
// CLAMPED: "domain": "macCatalyst",
// CLAMPED-NEXT: "introduced": {
// CLAMPED-NEXT:   "major": 13,
// CLAMPED-NEXT:   "minor": 1
// CLAMPED-NEXT: }
// CLAMPED-NEXT: }
@available(iOS 11, *)
public struct Clamped {}

// UNCLAMPED-LABEL: "precise": "s:8Inferred9UnclampedV",
// UNCLAMPED: "domain": "macCatalyst",
// UNCLAMPED-NEXT: "introduced": {
// UNCLAMPED-NEXT:   "major": 14,
// UNCLAMPED-NEXT:   "minor": 5
// UNCLAMPED-NEXT: }
// UNCLAMPED-NEXT: }
@available(iOS 14.5, *)
public struct Unclamped {}

// DEPRECATED-LABEL: "precise": "s:8Inferred10DeprecatedV",
// DEPRECATED: "domain": "macCatalyst",
// DEPRECATED-NEXT: "introduced": {
// DEPRECATED-NEXT:   "major": 13,
// DEPRECATED-NEXT:   "minor": 1
// DEPRECATED-NEXT: },
// DEPRECATED-NEXT: "deprecated": {
// DEPRECATED-NEXT:   "major": 15,
// DEPRECATED-NEXT:   "minor": 0
// DEPRECATED-NEXT: },
// DEPRECATED-NEXT: "message": "Use Unclamped instead."
// DEPRECATED-NEXT: }
@available(iOS, introduced: 8.0, deprecated: 15.0, message: "Use Unclamped instead.")
public struct Deprecated {}

// Explicit Mac Catalyst availability takes precedence over the iOS availability.
// EXPLICIT-LABEL: "precise": "s:8Inferred8ExplicitV",
// EXPLICIT: "domain": "macCatalyst",
// EXPLICIT-NEXT: "introduced": {
// EXPLICIT-NEXT:   "major": 15,
// EXPLICIT-NEXT:   "minor": 0
// EXPLICIT-NEXT: }
// EXPLICIT-NEXT: }
@available(iOS 13.0, macCatalyst 15.0, *)
public struct Explicit {}

// Availability inherited from the parent context is also inferred for Mac Catalyst.
@available(iOS 14.5, *)
public struct Outer {
  // INHERITED-LABEL: "precise": "s:8Inferred5OuterV6memberyyF",
  // INHERITED: "domain": "macCatalyst",
  // INHERITED-NEXT: "introduced": {
  // INHERITED-NEXT:   "major": 14,
  // INHERITED-NEXT:   "minor": 5
  // INHERITED-NEXT: }
  // INHERITED-NEXT: }
  public func member() {}
}
