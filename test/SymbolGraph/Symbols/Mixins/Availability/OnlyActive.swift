// RUN: %empty-directory(%t)
// RUN: %target-build-swift %s -module-name OnlyActive -emit-module -emit-module-path %t/
// RUN: %target-swift-symbolgraph-extract -module-name OnlyActive -I %t -pretty-print -active-platform-availability-only -output-dir %t
// RUN: %FileCheck %s --input-file %t/OnlyActive.symbols.json

// RUN: %empty-directory(%t)
// RUN: %swift -emit-module -parse-stdlib -target %target-cpu-apple-ios13.1-macabi %s -module-name OnlyActive -emit-module-path %t/OnlyActive.swiftmodule
// RUN: %swift-symbolgraph-extract -module-name OnlyActive -I %t -target %target-cpu-apple-ios13.1-macabi -pretty-print -active-platform-availability-only -output-dir %t
// RUN: %FileCheck %s --input-file %t/OnlyActive.symbols.json --check-prefix=CATALYST

// REQUIRES: OS=macosx

@available(macOS 10.9, iOS 8.0, macCatalyst 13.1, watchOS 8.0, tvOS 8.0, visionOS 1.0, *)
public struct S {}

// CHECK-NOT: iOS
// CHECK-NOT: macCatalyst
// CHECK: "domain": "macOS"
// CHECK-NOT: tvOS
// CHECK-NOT: visionOS
// CHECK-NOT: watchOS

// CATALYST-NOT: "domain": "iOS"
// CATALYST: "domain": "macCatalyst"
// CATALYST-NOT: "domain": "iOS"
// CATALYST-NOT: "domain": "macOS"
