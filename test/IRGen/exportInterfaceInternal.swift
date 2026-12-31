// RUN: %target-swift-frontend -emit-ir -parse-as-library -enable-library-evolution -module-name ExportInterface -Onone %s | %FileCheck %s
// RUN: %target-swift-frontend -emit-ir -parse-as-library -enable-library-evolution -module-name ExportInterface -O %s | %FileCheck %s
// RUN: %target-swift-frontend -emit-ir -parse-as-library -enable-library-evolution -module-name ExportInterface -Osize %s | %FileCheck %s
// RUN: %target-swift-frontend -emit-ir -parse-as-library -enable-library-evolution -module-name ExportInterface -O %s | %FileCheck %s --check-prefix=ELIMINATED

// SE-0497 guarantees a symbol even when the source-level declaration is internal or private.
// CHECK-DAG: define {{(protected |dllexport )?}}swiftcc i{{32|64}} @"$s15ExportInterface14internalSymbolyS2iF"
@export(interface) internal func internalSymbol(_ x: Int) -> Int { x &+ 1 }

// CHECK-DAG: define {{(protected |dllexport )?}}swiftcc i{{32|64}} @"$s15ExportInterface13privateSymbol{{[A-Za-z0-9_]+}}yS2iF"
@export(interface) private func privateSymbol(_ x: Int) -> Int { x &+ 2 }

// CHECK-DAG: define {{(protected |dllexport )?}}swiftcc i{{32|64}} @"$s15ExportInterface12publicSymbolyS2iF"
@export(interface) public func publicSymbol(_ x: Int) -> Int { x &+ 3 }

// CHECK-DAG: define {{(protected |dllexport )?}}swiftcc i{{32|64}} @"$s15ExportInterface8propertySivg"
@export(interface) internal var property: Int { 42 }

// ELIMINATED-NOT: define {{.*}}ordinaryInternal
// ELIMINATED-NOT: define {{.*}}ordinaryPrivate
internal func ordinaryInternal(_ x: Int) -> Int { x &+ 4 }
private func ordinaryPrivate(_ x: Int) -> Int { x &+ 5 }
