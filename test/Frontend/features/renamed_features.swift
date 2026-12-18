// Tests for a feature renamed using CompilerInvocation.cpp:getRenamedFeature().

// REQUIRES: swift_feature_ImportInlineArraysOnly

// Control: Without any flag, the feature is off.
// RUN: %target-swift-frontend -typecheck %s 2>&1 | %FileCheck %s --check-prefix=CHECK-QUIET --check-prefix=CHECK-NONE --allow-empty

// Control: New name is not diagnosed.
// RUN: %target-swift-frontend -typecheck -enable-experimental-feature ImportInlineArraysOnly %s 2>&1 | %FileCheck %s --check-prefix=CHECK-QUIET --check-prefix=CHECK-ENABLED

// Using the old name enables the feature and gives a diagnostic.
// RUN: %target-swift-frontend -typecheck -enable-experimental-feature ModernImportedCArraysOnly %s 2>&1 | %FileCheck %s --check-prefix=CHECK-RENAMED --check-prefix=CHECK-ENABLED

// The rename diagnostic belongs to the StrictLanguageFeatures group.
// RUN: %target-swift-frontend -typecheck -suppress-warnings -enable-experimental-feature ModernImportedCArraysOnly %s 2>&1 | %FileCheck %s --check-prefix=CHECK-QUIET --allow-empty
// RUN: not %target-swift-frontend -typecheck -Werror StrictLanguageFeatures -enable-experimental-feature ModernImportedCArraysOnly %s 2>&1 | %FileCheck %s --check-prefix=CHECK-RENAMED-ERROR

// Disabling via the old name is diagnosed too.
// RUN: %target-swift-frontend -typecheck -disable-experimental-feature ModernImportedCArraysOnly %s 2>&1 | %FileCheck %s --check-prefix=CHECK-RENAMED --check-prefix=CHECK-NONE

// Trying to use it as an upcoming feature gives both warnings.
// RUN: %target-swift-frontend -typecheck -Wwarning UnrecognizedStrictLanguageFeatures -enable-upcoming-feature ModernImportedCArraysOnly %s 2>&1 | %FileCheck %s --check-prefix=CHECK-RENAMED --check-prefix=CHECK-UPCOMING

// The rename is applied after the mode is split off.
// RUN: %target-swift-frontend -typecheck -enable-experimental-feature ModernImportedCArraysOnly:migrate %s 2>&1 | %FileCheck %s --check-prefix=CHECK-RENAMED --check-prefix=CHECK-NO-MIGRATE
// RUN: %target-swift-frontend -typecheck -enable-experimental-feature ModernImportedCArraysOnly:bogus %s 2>&1 | %FileCheck %s --check-prefix=CHECK-RENAMED --check-prefix=CHECK-BAD-MODE

// Mixed uses of the old and new spellings.
// RUN: %target-swift-frontend -typecheck -enable-experimental-feature ModernImportedCArraysOnly -disable-experimental-feature ImportInlineArraysOnly %s 2>&1 | %FileCheck %s --check-prefix=CHECK-RENAMED --check-prefix=CHECK-NONE
// RUN: %target-swift-frontend -typecheck -disable-experimental-feature ImportInlineArraysOnly -enable-experimental-feature ModernImportedCArraysOnly %s 2>&1 | %FileCheck %s --check-prefix=CHECK-RENAMED --check-prefix=CHECK-ENABLED
// RUN: %target-swift-frontend -typecheck -enable-experimental-feature ImportInlineArraysOnly -enable-experimental-feature ModernImportedCArraysOnly %s 2>&1 | %FileCheck %s --check-prefix=CHECK-RENAMED --check-prefix=CHECK-ENABLED

// CHECK-QUIET-NOT: has been renamed

// CHECK-RENAMED: warning: feature 'ModernImportedCArraysOnly' has been renamed to 'ImportInlineArraysOnly'
// CHECK-RENAMED-NOT: has been renamed
// CHECK-RENAMED-ERROR: error: feature 'ModernImportedCArraysOnly' has been renamed to 'ImportInlineArraysOnly'

// CHECK-NO-MIGRATE: warning: feature 'ImportInlineArraysOnly' does not support migration mode
// CHECK-BAD-MODE: warning: 'bogus' is not a recognized mode for feature 'ImportInlineArraysOnly'
// CHECK-UPCOMING: warning: 'ImportInlineArraysOnly' is not a recognized upcoming feature

// Verify what actually got enabled.
#if hasFeature(ImportInlineArraysOnly)
#warning("ImportInlineArraysOnly enabled")
#endif

// CHECK-ENABLED: ImportInlineArraysOnly enabled

// CHECK-NONE-NOT: ImportInlineArraysOnly enabled
