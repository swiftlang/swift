// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// The defining module builds fine; the cast lives in the consuming module.
// RUN: %target-swift-frontend -enable-experimental-feature Embedded -wmo -parse-as-library -c -I %t %t/Lib.swift -o %t/Lib.o -emit-module -emit-module-path %t/Lib.swiftmodule -emit-empty-object-file
// RUN: %target-swift-frontend -enable-experimental-feature Embedded -wmo -parse-as-library -emit-ir -verify -Wwarning NonUniqueTypeMetadata -I %t %t/Main.swift -o %t/Main.ll
// RUN: %FileCheck %s < %t/Main.ll

// The performance hint is off by default.
// RUN: %target-swift-frontend -enable-experimental-feature Embedded -wmo -parse-as-library -emit-ir -I %t %t/Main.swift -o /dev/null 2>&1 | %FileCheck %s --check-prefix=DEFAULT --allow-empty
// DEFAULT-NOT: warning:

// REQUIRES: swift_feature_Embedded

// A class-bound existential downcast to a concrete class defined in another
// module: the class's type metadata is emitted per-module unless it is
// @export(interface), so the metadata record the cast compares against may
// differ from the one the allocating module stamped into the object. The cast
// then compares the types' mangled names; hint at @export(interface).
// rdar://179424428, rdar://185587733

//--- Lib.swift

public protocol WriterProtocol: AnyObject {}
public protocol ResourceWriter: WriterProtocol {}

public final class PSWriterM3Demo: ResourceWriter {
  public init() {}
}

//--- Main.swift

import Lib

// The writer is passed in as an existential so its dynamic type is opaque and
// the cast cannot be folded away.

public func conditionalCast(_ w: any ResourceWriter) -> PSWriterM3Demo? {
  return w as? PSWriterM3Demo // expected-warning {{casting to 'PSWriterM3Demo' may compare type names at runtime because its type metadata is not unique in embedded Swift; mark 'PSWriterM3Demo' with '@export(interface)' in its defining module to compare by address}}
}

public func forcedCast(_ w: any ResourceWriter) -> PSWriterM3Demo {
  return w as! PSWriterM3Demo // expected-warning {{casting to 'PSWriterM3Demo' may compare type names at runtime because its type metadata is not unique in embedded Swift; mark 'PSWriterM3Demo' with '@export(interface)' in its defining module to compare by address}}
}

// The isa pointer is compared first; only if it differs are the names compared.
// CHECK-LABEL: define {{.*}}@"$e4Main15conditionalCasty3Lib14PSWriterM3DemoCSgAC14ResourceWriter_pF"
// CHECK: [[SAME:%.*]] = icmp eq ptr
// CHECK: br i1 [[SAME]], label %[[CONT:.*]], label %[[SLOW:.*]]
// CHECK: [[SLOW]]:
// CHECK: call {{.*}}i1 @swift_isSameTypeMetadata(ptr
// CHECK: [[CONT]]:
// CHECK: phi i1 [ true,
