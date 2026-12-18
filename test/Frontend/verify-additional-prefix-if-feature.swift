// -verify-additional-prefix-if-feature F:on-prefix:off-prefix adds on-prefix
// when feature F is enabled for the invocation and off-prefix otherwise.

// RUN: %target-typecheck-verify-swift -verify-additional-prefix-if-feature ExistentialAny:on-:off-
// RUN: %target-typecheck-verify-swift -verify-additional-prefix-if-feature ExistentialAny:on-:off- -enable-upcoming-feature ExistentialAny

// Either prefix may be empty. With the feature off and an empty off-prefix,
// neither prefixed expectation below applies, so the error is unexpected.
// RUN: not %target-swift-frontend -typecheck -verify %s -verify-additional-prefix-if-feature ExistentialAny:on-: 2>&1 | %FileCheck %s --check-prefix=EMPTY
// EMPTY: error: unexpected error produced: cannot convert value of type 'String' to specified type 'Int'

// RUN: not %target-swift-frontend -typecheck %s -verify-additional-prefix-if-feature ExistentialAny:on- 2>&1 | %FileCheck %s --check-prefix=MALFORMED
// MALFORMED: error: invalid value 'ExistentialAny:on-' in '-verify-additional-prefix-if-feature ExistentialAny:on-'

// RUN: not %target-swift-frontend -typecheck %s -verify-additional-prefix-if-feature NoSuchFeature:on-:off- 2>&1 | %FileCheck %s --check-prefix=UNKNOWN
// UNKNOWN: error: invalid value 'NoSuchFeature:on-:off-' in '-verify-additional-prefix-if-feature NoSuchFeature:on-:off-'

// REQUIRES: swift_feature_ExistentialAny

let x: Int = "" // expected-on-error {{cannot convert value of type 'String' to specified type 'Int'}}
                // expected-off-error@-1 {{cannot convert value of type 'String' to specified type 'Int'}}
