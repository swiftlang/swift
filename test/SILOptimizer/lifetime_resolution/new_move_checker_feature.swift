// RUN: %target-swift-frontend -emit-sil -Xllvm -sil-print-pass-name %s -o /dev/null 2>&1 | %FileCheck %s --check-prefix=OFF
// RUN: %target-swift-frontend -emit-sil -enable-experimental-feature NewMoveChecker -Xllvm -sil-print-pass-name %s -o /dev/null 2>&1 | %FileCheck %s --check-prefix=ON
// RUN: %target-swift-frontend -emit-sil -enable-lifetime-resolution -Xllvm -sil-print-pass-name %s -o /dev/null 2>&1 | %FileCheck %s --check-prefix=ON
// RUN: %target-swift-frontend -emit-sil -enable-experimental-feature NewMoveChecker -disable-lifetime-resolution -Xllvm -sil-print-pass-name %s -o /dev/null 2>&1 | %FileCheck %s --check-prefix=OFF

// REQUIRES: swift_feature_NewMoveChecker

// OFF-NOT: LifetimeResolution
// ON: LifetimeResolution

func f() {}
// RUN: %target-swift-frontend -enable-sil-opaque-values -emit-sil -Xllvm -sil-print-pass-name %s -o /dev/null > /dev/null
// RUN: %target-swift-frontend -enable-sil-opaque-values -emit-sil -enable-experimental-feature NewMoveChecker -Xllvm -sil-print-pass-name %s -o /dev/null > /dev/null
// RUN: %target-swift-frontend -enable-sil-opaque-values -emit-sil -enable-lifetime-resolution -Xllvm -sil-print-pass-name %s -o /dev/null > /dev/null
// RUN: %target-swift-frontend -enable-sil-opaque-values -emit-sil -enable-experimental-feature NewMoveChecker -disable-lifetime-resolution -Xllvm -sil-print-pass-name %s -o /dev/null > /dev/null
