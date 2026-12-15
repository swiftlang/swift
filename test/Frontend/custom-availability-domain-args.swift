// RUN: not %target-swift-frontend -typecheck %s \
// RUN:  -enable-experimental-feature CustomAvailability \
// RUN:  -define-dynamic-versioned-availability-domain MissingPredicate \
// RUN:  -define-dynamic-versioned-availability-domain EmptyPredicate= \
// RUN:  -define-dynamic-versioned-availability-domain =missing_domain \
// RUN:  -define-dynamic-versioned-availability-domain InvalidPredicate=not-an-identifier \
// RUN:  -define-dynamic-versioned-availability-domain OverriddenDomain=not-an-identifier \
// RUN:  -define-enabled-availability-domain OverriddenDomain \
// RUN:  -define-dynamic-availability-domain DynamicWithoutPredicate \
// RUN:  -define-dynamic-availability-domain DynamicWithPredicate=dynamic_predicate \
// RUN:  -define-dynamic-availability-domain DynamicEmptyPredicate= \
// RUN:  -define-dynamic-availability-domain =dynamic_missing_domain \
// RUN:  -define-dynamic-availability-domain DynamicInvalidPredicate=not-an-identifier \
// RUN:  -define-dynamic-availability-domain UnversionedSharedPredicate=unversioned_shared_predicate \
// RUN:  -define-dynamic-availability-domain OtherUnversionedSharedPredicate=unversioned_shared_predicate \
// RUN:  -define-dynamic-availability-domain DynamicSharedPredicate=shared_predicate \
// RUN:  -define-dynamic-versioned-availability-domain VersionedSharedPredicate=shared_predicate \
// RUN:  2>&1 | %FileCheck %s --implicit-check-not=DynamicWithPredicate --implicit-check-not=DynamicWithoutPredicate --implicit-check-not=UnversionedSharedPredicate

// REQUIRES: swift_feature_CustomAvailability

// CHECK-DAG: error: invalid value 'MissingPredicate' in '-define-dynamic-versioned-availability-domain MissingPredicate'
// CHECK-DAG: error: invalid value 'EmptyPredicate=' in '-define-dynamic-versioned-availability-domain EmptyPredicate='
// CHECK-DAG: error: invalid value '=missing_domain' in '-define-dynamic-versioned-availability-domain =missing_domain'
// CHECK-DAG: error: invalid value 'InvalidPredicate=not-an-identifier' in '-define-dynamic-versioned-availability-domain InvalidPredicate=not-an-identifier'
// CHECK-DAG: error: invalid value 'OverriddenDomain=not-an-identifier' in '-define-dynamic-versioned-availability-domain OverriddenDomain=not-an-identifier'
// CHECK-DAG: error: invalid value 'DynamicEmptyPredicate=' in '-define-dynamic-availability-domain DynamicEmptyPredicate='
// CHECK-DAG: error: invalid value '=dynamic_missing_domain' in '-define-dynamic-availability-domain =dynamic_missing_domain'
// CHECK-DAG: error: invalid value 'DynamicInvalidPredicate=not-an-identifier' in '-define-dynamic-availability-domain DynamicInvalidPredicate=not-an-identifier'

// A predicate can be shared by unversioned domains, but not by both versioned
// and unversioned domains.
// CHECK-DAG: error: unsupported argument combination: '-define-dynamic-availability-domain DynamicSharedPredicate=shared_predicate' and '-define-dynamic-versioned-availability-domain VersionedSharedPredicate=shared_predicate'
