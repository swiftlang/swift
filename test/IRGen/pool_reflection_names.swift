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

// RUN: %target-swift-frontend -parse-as-library -emit-irgen -enable-experimental-feature PoolReflectionNames %s | %FileCheck %s --check-prefix=POOLED
// RUN: %target-swift-frontend -parse-as-library -emit-irgen %s | %FileCheck %s --check-prefix=DEFAULT
// REQUIRES: OS_BINFMT=mach-o
// REQUIRES: swift_feature_PoolReflectionNames

public protocol Reflectable {
  associatedtype A
}

public struct Reflected: Reflectable {
  public typealias A = Int
  public var a: Int
}

// POOLED-DAG: @swift.reflstr.41 = linkonce_odr {{.*}}hidden constant {{.*}} c"A\00", section "__TEXT,__swift5_reflstr, regular"
// POOLED-DAG: @swift.reflstr.61 = linkonce_odr {{.*}}hidden constant {{.*}} c"a\00", section "__TEXT,__swift5_reflstr, regular"
// DEFAULT-DAG: private constant {{.*}} c"A\00", section "__TEXT,__swift5_reflstr, regular"
// DEFAULT-DAG: private constant {{.*}} c"a\00", section "__TEXT,__swift5_reflstr, regular"
