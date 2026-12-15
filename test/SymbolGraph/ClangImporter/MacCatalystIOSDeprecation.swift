// REQUIRES: maccatalyst_support

// RUN: %empty-directory(%t)
// RUN: split-file %s %t
// RUN: %target-swift-symbolgraph-extract %clang-importer-sdk-nosource -target %target-cpu-apple-ios13.1-macabi -module-name IOSDeprecation -I %t -pretty-print -output-dir %t
// RUN: %FileCheck %s --input-file %t/IOSDeprecation.symbols.json
// RUN: %FileCheck %s --input-file %t/IOSDeprecation.symbols.json --check-prefix=DROPPED

//--- module.modulemap
module IOSDeprecation {
  header "IOSDeprecation.h"
}

//--- IOSDeprecation.h
// Declarations deprecated on iOS 7 or earlier are unavailable on Mac Catalyst.
// DROPPED-NOT: "precise": "c:@F@deprecatedInIOS6"
void deprecatedInIOS6(void) __attribute__((availability(ios, introduced=2.0, deprecated=6.0)));
// The iOS availability is retained as deprecated.
// CHECK-LABEL: "precise": "c:@F@deprecatedInIOS6WithMacCatalyst"
// CHECK:      "availability": [
// CHECK-NEXT:   {
// CHECK-NEXT:     "domain": "iOS",
// CHECK-NEXT:     "introduced": {
// CHECK-NEXT:       "major": 2,
// CHECK-NEXT:       "minor": 0
// CHECK-NEXT:     },
// CHECK-NEXT:     "deprecated": {
// CHECK-NEXT:       "major": 6,
// CHECK-NEXT:       "minor": 0
// CHECK-NEXT:     }
// CHECK-NEXT:   },
// CHECK-NEXT:   {
// CHECK-NEXT:     "domain": "macCatalyst",
// CHECK-NEXT:     "introduced": {
// CHECK-NEXT:       "major": 13,
// CHECK-NEXT:       "minor": 1
// CHECK-NEXT:     }
// CHECK-NEXT:   }
// CHECK-NEXT: ]
void deprecatedInIOS6WithMacCatalyst(void) __attribute__((availability(ios, introduced=2.0, deprecated=6.0))) __attribute__((availability(maccatalyst, introduced=13.1)));
