// Clients deserialize the vtable of a public @export(interface) class. None of
// its entries may keep private linkage.

// RUN: %empty-directory(%t)
// RUN: split-file %s %t
// RUN: %empty-directory(%t/Onone)
// RUN: %empty-directory(%t/O)
// RUN: %empty-directory(%t/Interface)
// RUN: %empty-directory(%t/InterfaceO)

// RUN: %target-swift-frontend -c -emit-module -o %t/Onone/Lib.o %t/Lib.swift -parse-as-library -module-name Lib -enable-experimental-feature Embedded -Onone
// RUN: %target-swift-frontend -c -I %t/Onone -o %t/Onone/Main.o %t/Main.swift -parse-as-library -module-name Main -enable-experimental-feature Embedded -Onone -D REVEAL
// RUN: %if executable_test %{ %target-embedded-link %target-clang-resource-dir-opt %t/Onone/Lib.o %t/Onone/Main.o -o %t/Onone/a.out %}
// RUN: %if executable_test %{ %target-run %t/Onone/a.out | %FileCheck -check-prefixes CHECK,REVEAL %s %}
// RUN: %target-sil-opt %t/Onone/Lib.swiftmodule -enable-experimental-feature Embedded -emit-sorted-sil | %FileCheck -check-prefixes SIL,SIL-ONONE %s

// RUN: %target-swift-frontend -c -emit-module -o %t/O/Lib.o %t/Lib.swift -parse-as-library -module-name Lib -enable-experimental-feature Embedded -O
// RUN: %target-swift-frontend -c -I %t/O -o %t/O/Main.o %t/Main.swift -parse-as-library -module-name Main -enable-experimental-feature Embedded -O -D REVEAL
// RUN: %if executable_test %{ %target-embedded-link %target-clang-resource-dir-opt %t/O/Lib.o %t/O/Main.o -o %t/O/a.out %}
// RUN: %if executable_test %{ %target-run %t/O/a.out | %FileCheck -check-prefixes CHECK,REVEAL %s %}
// RUN: %target-sil-opt %t/O/Lib.swiftmodule -enable-experimental-feature Embedded -emit-sorted-sil | %FileCheck -check-prefix SIL %s

// sil-opt prints no linkage for a Lib function without a body.
// RUN: %target-swift-frontend -c -emit-module -o %t/Interface/Lib.o %t/Lib.swift -parse-as-library -module-name Lib -enable-experimental-feature Embedded -enable-experimental-feature CodeGenerationModel=interface
// RUN: %target-swift-frontend -c -I %t/Interface -o %t/Interface/Main.o %t/Main.swift -parse-as-library -module-name Main -enable-experimental-feature Embedded -enable-experimental-feature CodeGenerationModel=interface
// RUN: %if executable_test %{ %target-embedded-link %target-clang-resource-dir-opt %t/Interface/Lib.o %t/Interface/Main.o -o %t/Interface/a.out %}
// RUN: %if executable_test %{ %target-run %t/Interface/a.out | %FileCheck %s %}
// RUN: %target-sil-opt %t/Interface/Lib.swiftmodule -enable-experimental-feature Embedded -emit-sorted-sil | %FileCheck -check-prefix INTERFACE %s
// RUN: %target-swift-frontend -emit-sil %t/Lib.swift -parse-as-library -module-name Lib -enable-experimental-feature Embedded -enable-experimental-feature CodeGenerationModel=interface | %FileCheck -check-prefix EMIT %s

// RUN: %target-swift-frontend -c -emit-module -o %t/InterfaceO/Lib.o %t/Lib.swift -parse-as-library -module-name Lib -enable-experimental-feature Embedded -enable-experimental-feature CodeGenerationModel=interface -O
// RUN: %target-swift-frontend -c -I %t/InterfaceO -o %t/InterfaceO/Main.o %t/Main.swift -parse-as-library -module-name Main -enable-experimental-feature Embedded -enable-experimental-feature CodeGenerationModel=interface -O
// RUN: %if executable_test %{ %target-embedded-link %target-clang-resource-dir-opt %t/InterfaceO/Lib.o %t/InterfaceO/Main.o -o %t/InterfaceO/a.out %}
// RUN: %if executable_test %{ %target-run %t/InterfaceO/a.out | %FileCheck %s %}

// REQUIRES: swift_feature_Embedded

//--- Lib.swift

open class Base {
  public convenience init() { self.init(size: 1) }

  fileprivate init(size: Int) {}

  fileprivate func hook() -> Int { 1 }

  public func run() -> Int { hook() }
}

// INTERFACE-DAG: sil_vtable [serialized] Leaf {
// INTERFACE-DAG: sil [export_interface] {{.*}}@$e3Lib4LeafC4hook{{.*}} -> Int{{$}}
// SIL-DAG: sil_vtable [serialized] Leaf {
// SIL-DAG: #Base.init!allocator: {{.*}} : @$e3Lib4LeafC4size{{.*}}fC [override]
// SIL-DAG: #Base.hook: {{.*}} : @$e3Lib4LeafC4hook{{.*}} [override]
// SIL-DAG: sil [serialized] {{.*}}@$e3Lib4LeafC4size{{.*}}fC :
// SIL-DAG: sil [serialized] {{.*}}@$e3Lib4LeafC4hook{{.*}} :
// EMIT-DAG: sil [exact_self_class] [export_interface] @$e3Lib4LeafC4size{{.*}}fC :
// EMIT-DAG: sil [export_interface] @$e3Lib4LeafC4hook{{.*}} :
@export(interface)
public final class Leaf: Base {
  // The vtable entry for the uninherited `init(size:)` is a stub.
  public init(value: Int) { super.init(size: value) }

  fileprivate override func hook() -> Int { 41 }
}

// Only the vtables refer to `sides()` in serialized SIL, and -O removes it
// from them.
// SIL-ONONE-DAG: sil_vtable [serialized] Triangle {
// SIL-ONONE-DAG: #Shape.sides: {{.*}} : @$e3Lib5ShapeC5sides{{.*}} [inherited]
// SIL-ONONE-DAG: sil [serialized] {{.*}}@$e3Lib5ShapeC5sides{{.*}} :
// EMIT-DAG: sil [export_interface] @$e3Lib5ShapeC5sides{{.*}} :
@export(interface)
open class Shape {
  public init() {}

  fileprivate func sides() -> Int { 3 }

  @export(interface)
  public func count() -> Int { sides() }
}

// Do not subclass Shape in the client. The client would then declare
// `sides()` itself and never deserialize its private linkage.
@export(interface)
public final class Triangle: Shape {}

// A thunk adapts `Fixed.find()` to return `Int?`. The thunk is a private
// vtable entry too.
// SIL-DAG: sil [serialized] [thunk] {{.*}}@$e3Lib5FixedC4find{{.*}}TV :
// EMIT-DAG: sil [thunk] @$e3Lib5FixedC4find{{.*}}TV :
open class Lookup {
  public init() {}

  open func find() -> Int? { nil }
}

@export(interface)
public final class Fixed: Lookup {
  public override func find() -> Int { 6 }
}

// The client declares `secret()` itself for Gadget. Only the two lines below
// check the linkage of `secret()`.
// SIL-DAG: sil [serialized] {{.*}}@$e3Lib6WidgetC6secret{{.*}} :
// EMIT-DAG: sil [export_interface] @$e3Lib6WidgetC6secret{{.*}} :
@export(interface)
open class Widget {
  public init() {}

  fileprivate func secret() -> Int { 7 }

  public func reveal() -> Int { secret() }

  open func value() -> Int { 40 }
}

// The override makes `reveal()` call `secret()` through the vtable.
final class Sibling: Widget {
  fileprivate override func secret() -> Int { 9 }
}

public func sibling() -> Widget { Sibling() }

// The vtable of an internal @export(interface) class is not serialized.
// SIL-DAG: sil private [serialized] {{.*}}@$e3Lib10UnexportedC4hook{{.*}} :
// EMIT-DAG: sil private [export_interface] @$e3Lib10UnexportedC4hook{{.*}} :
@export(interface)
final class Unexported: Base {
  init() { super.init(size: 2) }

  fileprivate override func hook() -> Int { 5 }
}

public func unexported() -> Base { Unexported() }

//--- Main.swift

import Lib

final class Gadget: Widget {
  override func value() -> Int { super.value() + 2 }
}

@main
struct Main {
  static func main() {
    // CHECK: {{^}}1{{$}}
    print(Base().run())
    // CHECK-NEXT: {{^}}41{{$}}
    print(Leaf(value: 0).run())
    // CHECK-NEXT: {{^}}3{{$}}
    print(Triangle().count())
    // CHECK-NEXT: {{^}}6{{$}}
    // CHECK-NEXT: {{^}}6{{$}}
    print(Fixed().find())
    let lookup: Lookup = Fixed()
    print(lookup.find() ?? 0)
    // CHECK-NEXT: {{^}}40{{$}}
    // CHECK-NEXT: {{^}}42{{$}}
    let widgets: [Widget] = [Widget(), Gadget()]
    for w in widgets { print(w.value()) }
#if REVEAL
    // FIXME: In the interface model, `Gadget().reveal()` traps. Pass -D REVEAL
    // in the interface-model RUN lines once the trap is fixed.
    // REVEAL-NEXT: {{^}}7{{$}}
    print(Gadget().reveal())
#endif
    // CHECK-NEXT: {{^}}9{{$}}
    print(sibling().reveal())
    // CHECK-NEXT: {{^}}5{{$}}
    print(unexported().run())
  }
}
