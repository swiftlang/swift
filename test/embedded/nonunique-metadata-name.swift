// Embedded Swift type metadata is preceded by a header word holding the
// type's mangled name if the metadata is not unique, or null if it is unique
// (rdar://185587733).

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// RUN: %target-swift-frontend -enable-experimental-feature Embedded -parse-as-library -wmo -emit-ir %t/Lib.swift -module-name Lib -emit-module -emit-module-path %t/Lib.swiftmodule -o %t/Lib.ll
// RUN: %FileCheck %s --check-prefix=LIB < %t/Lib.ll
// RUN: %target-swift-frontend -enable-experimental-feature Embedded -parse-as-library -wmo -emit-ir -I %t %t/Main.swift -o %t/Main.ll
// RUN: %FileCheck %s --check-prefix=MAIN < %t/Main.ll

// REQUIRES: swift_feature_Embedded

//--- Lib.swift

public class C {
  public init() {}
}

@export(interface)
public class UniqueC {
  public init() {}
}

public struct S {
  public init() {}
}

@export(interface)
public struct UniqueS {
  public init() {}
}

public struct G<T> {
  public init() {}
}

@inline(never)
public func use(_ t: Any.Type) {}

public func useAll() {
  use(C.self)
  use(UniqueC.self)
  use(S.self)
  use(UniqueS.self)
  use(G<Int>.self)
  use((Int, Int).self)
}

// The home module's copy of a non-unique type's metadata has a name, too.
// LIB-DAG: @"$e3Lib1CCMf" = {{.*}} <{ ptr [[C_NAME:@[^,]*]], ptr @"$eBoWV",
// LIB-DAG: @"$e3Lib7UniqueCCMf" = {{.*}} <{ ptr null, ptr @"$eBoWV",
// LIB-DAG: @"$e3Lib1SVMf" = {{.*}} <{ ptr [[S_NAME:@[^,]*]], ptr @"$e3Lib1SVWV", i64 512 }>
// LIB-DAG: @"$e3Lib7UniqueSVMf" = {{.*}} <{ ptr null, ptr @"$e3Lib7UniqueSVWV", i64 512 }>
// LIB-DAG: @"$e3Lib1GVySiGMf" = linkonce_odr hidden {{.*}} <{ ptr [[G_NAME:@[^,]*]], ptr
// LIB-DAG: @"$eSi_SitMf" = linkonce_odr hidden {{.*}} <{ ptr [[T_NAME:@[^,]*]], ptr @"$eSi_SitWV", i64 769 }>
// LIB-DAG: [[C_NAME]] = {{.*}} c"3Lib1CC\00"
// LIB-DAG: [[S_NAME]] = {{.*}} c"3Lib1SV\00"
// LIB-DAG: [[G_NAME]] = {{.*}} c"3Lib1GVySiG\00"
// LIB-DAG: [[T_NAME]] = {{.*}} c"Si_Sit\00"

// Uses refer to the address point, two words into the record.
// LIB-DAG: getelementptr inbounds (%swift.embedded_existential_type, ptr @"$e3Lib1SVMf", i32 0, i32 2)

//--- Main.swift

import Lib

public func useAllFromMain() {
  use(C.self)
  use(UniqueC.self)
  use(S.self)
  use(UniqueS.self)
}

// An importing module's copy has the same name as the home module's copy.
// MAIN-DAG: @"$e3Lib1CCMf" = linkonce_odr hidden {{.*}} <{ ptr [[C_NAME:@[^,]*]], ptr @"$eBoWV",
// MAIN-DAG: @"$e3Lib1SVMf" = linkonce_odr hidden {{.*}} <{ ptr [[S_NAME:@[^,]*]], ptr @"$e3Lib1SVWV", i64 512 }>
// MAIN-DAG: [[C_NAME]] = {{.*}} c"3Lib1CC\00"
// MAIN-DAG: [[S_NAME]] = {{.*}} c"3Lib1SV\00"

// Unique metadata is only referenced, not emitted.
// MAIN-DAG: @"$e3Lib7UniqueCCMf" = external {{.*}}global %swift.embedded_existential_type
// MAIN-DAG: @"$e3Lib7UniqueSVMf" = external {{.*}}global %swift.embedded_existential_type
