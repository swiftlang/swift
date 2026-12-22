// RUN: %target-swift-frontend %s -emit-sil \
// RUN:   -o /dev/null \
// RUN:   -I %S/Inputs \
// RUN:   -verify \
// RUN:   -enable-experimental-feature LifetimeDependence
// RUN: %target-swift-frontend -enable-lifetime-resolution %s -emit-sil \
// RUN:   -o /dev/null \
// RUN:   -I %S/Inputs \
// RUN:   -verify \
// RUN:   -enable-experimental-feature LifetimeDependence

// REQUIRES: swift_feature_LifetimeDependence

// Test that lifetime dependence diagnostics continues to older (early
// 2025) .swiftinterface files. Source-level diagnostics are stricter.

import lifetime_depend_diagnose
// RUN: %target-swift-frontend -enable-sil-opaque-values %s -emit-sil -o /dev/null -I %S/Inputs -verify -enable-experimental-feature LifetimeDependence
// RUN: %target-swift-frontend -enable-sil-opaque-values -enable-lifetime-resolution %s -emit-sil -o /dev/null -I %S/Inputs -verify -enable-experimental-feature LifetimeDependence
