// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// Marking the class @export(interface) gives it a unique metadata definition,
// so the cross-module downcast is a plain address comparison and must not be
// diagnosed.
// RUN: %target-swift-frontend -enable-experimental-feature Embedded -wmo -parse-as-library -c -I %t %t/Lib.swift -o %t/Lib.o -emit-module -emit-module-path %t/Lib.swiftmodule -emit-empty-object-file
// RUN: %target-swift-frontend -enable-experimental-feature Embedded -wmo -parse-as-library -emit-ir -verify -Wwarning NonUniqueTypeMetadata -I %t %t/Main.swift -o %t/Main.ll
// RUN: %FileCheck %s < %t/Main.ll

// REQUIRES: swift_feature_Embedded

// rdar://179424428

//--- Lib.swift

public protocol WriterProtocol: AnyObject {}
public protocol ResourceWriter: WriterProtocol {}

@export(interface)
public final class PSWriterM3Demo: ResourceWriter {
  public init() {}
}

@inline(never)
public func makeWriter() -> any ResourceWriter { PSWriterM3Demo() }

//--- Main.swift

import Lib

public func conditionalCast() -> Bool {
  let w = makeWriter()
  return (w as? PSWriterM3Demo) != nil // no warning: @export(interface) makes the metadata unique
}

// CHECK-LABEL: define {{.*}}@"$e4Main15conditionalCastSbyF"
// CHECK-NOT: swift_isSameTypeMetadata
// CHECK: icmp
// CHECK-NOT: swift_isSameTypeMetadata
// CHECK: ret
