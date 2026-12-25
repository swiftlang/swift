//===----------------------------------------------------------------------===//
//
// This source file is part of the Swift.org open source project
//
// Copyright (c) 2026 Apple Inc. and the Swift project authors
// Licensed under Apache License v2.0 with Runtime Library Exception
//
// See https://swift.org/LICENSE.txt for license information
// See https://swift.org/CONTRIBUTORS.txt for the list of Swift project authors
//
//===----------------------------------------------------------------------===//

// RUN: %target-swift-frontend -Onone -emit-irgen -enable-experimental-feature DeduplicateCaptureDescriptors %s | %FileCheck %s --check-prefix=DEDUPLICATED
// RUN: %target-swift-frontend -Onone -emit-irgen %s | %FileCheck %s --check-prefix=DEFAULT
// REQUIRES: OS_BINFMT=mach-o
// REQUIRES: swift_feature_DeduplicateCaptureDescriptors

public func firstIntCapture(_ value: Int) -> () -> Int {
  { value + 1 }
}

public func secondIntCapture(_ value: Int) -> () -> Int {
  { value + 2 }
}

public func stringCapture(_ value: String) -> () -> String {
  { value }
}

public func firstGenericCapture<T>(_ value: T) -> () -> T {
  { value }
}

public func secondGenericCapture<T>(_ value: T) -> () -> T {
  { value }
}

// DEDUPLICATED-COUNT-3: section "__TEXT,__swift5_capture, regular"
// DEDUPLICATED-NOT: section "__TEXT,__swift5_capture, regular"
// DEFAULT-COUNT-5: section "__TEXT,__swift5_capture, regular"
// DEFAULT-NOT: section "__TEXT,__swift5_capture, regular"
