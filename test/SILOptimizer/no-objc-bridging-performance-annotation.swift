// RUN: %target-swift-frontend -parse-as-library -emit-sil %s -o /dev/null -verify
// REQUIRES: swift_stdlib_no_asserts,optimized_stdlib
// REQUIRES: objc_interop, OS=macosx

import Foundation

@_noObjCBridging
func useOfExistentialNoObjc() -> NSArray.Type {
  NSArray.self // expected-error{{calls of Objective-C methods can have unpredictable performance}}
}
// RUN: %target-swift-frontend -enable-sil-opaque-values -parse-as-library -emit-sil %s -o /dev/null -verify
