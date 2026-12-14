// RUN: not %target-swift-frontend -typecheck %s \
// RUN:  -enable-experimental-feature CustomAvailability \
// RUN:  -define-dynamic-versioned-availability-domain MissingPredicate \
// RUN:  -define-dynamic-versioned-availability-domain EmptyPredicate= \
// RUN:  -define-dynamic-versioned-availability-domain =missing_domain \
// RUN:  -define-dynamic-versioned-availability-domain InvalidPredicate=not-an-identifier \
// RUN:  -define-dynamic-versioned-availability-domain OverriddenDomain=not-an-identifier \
// RUN:  -define-enabled-availability-domain OverriddenDomain \
// RUN:  2>&1 | %FileCheck %s

// REQUIRES: swift_feature_CustomAvailability

// CHECK-DAG: error: invalid value 'MissingPredicate' in '-define-dynamic-versioned-availability-domain MissingPredicate'
// CHECK-DAG: error: invalid value 'EmptyPredicate=' in '-define-dynamic-versioned-availability-domain EmptyPredicate='
// CHECK-DAG: error: invalid value '=missing_domain' in '-define-dynamic-versioned-availability-domain =missing_domain'
// CHECK-DAG: error: invalid value 'InvalidPredicate=not-an-identifier' in '-define-dynamic-versioned-availability-domain InvalidPredicate=not-an-identifier'
// CHECK-DAG: error: invalid value 'OverriddenDomain=not-an-identifier' in '-define-dynamic-versioned-availability-domain OverriddenDomain=not-an-identifier'
