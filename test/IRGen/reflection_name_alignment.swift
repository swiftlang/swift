// RUN: %target-swift-frontend -parse-as-library -emit-irgen -Onone -enable-experimental-feature ByteAlignedReflectionNames %s | %FileCheck %s --check-prefix=ALIGNED
// RUN: %target-swift-frontend -parse-as-library -emit-irgen -O -enable-experimental-feature ByteAlignedReflectionNames %s | %FileCheck %s --check-prefix=ALIGNED
// RUN: %target-swift-frontend -parse-as-library -emit-irgen -Osize -enable-experimental-feature ByteAlignedReflectionNames %s | %FileCheck %s --check-prefix=ALIGNED
// RUN: %target-swift-frontend -parse-as-library -emit-irgen -Osize %s | %FileCheck %s --check-prefix=DEFAULT
// REQUIRES: OS=macosx || OS=ios || OS=tvos || OS=watchos || OS=xros
// REQUIRES: swift_feature_ByteAlignedReflectionNames

public protocol Reflectable {
  associatedtype AssociatedReflectionName
}

public struct Reflected: Reflectable {
  public typealias AssociatedReflectionName = Int
  public var storedReflectionName: Int
}

// ALIGNED-DAG: private constant {{.*}} c"storedReflectionName\00", section "__TEXT,__swift5_reflstr, regular", no_sanitize_address, align 1{{$}}
// ALIGNED-DAG: private constant {{.*}} c"AssociatedReflectionName\00", section "__TEXT,__swift5_reflstr, regular", no_sanitize_address, align 1{{$}}
// DEFAULT-DAG: private constant {{.*}} c"storedReflectionName\00", section "__TEXT,__swift5_reflstr, regular", no_sanitize_address{{$}}
// DEFAULT-DAG: private constant {{.*}} c"AssociatedReflectionName\00", section "__TEXT,__swift5_reflstr, regular", no_sanitize_address{{$}}
