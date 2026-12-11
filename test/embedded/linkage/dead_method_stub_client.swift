// A client that uses another module's class can have the class's methods in
// its SIL module, then see them become dead once the optimizer removes their
// uses. Those methods have non-unique definitions in Embedded Swift, so the
// client must not define their symbols as strong aliases to the dead-method
// stub: that collides with the defining module's own definition at link time.

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// RUN: %target-swift-frontend %t/Engine.swift -parse-as-library -module-name Engine -enable-experimental-feature Embedded -wmo -O -emit-module -emit-module-path %t/Modules/Engine.swiftmodule -emit-ir -o %t/Engine.ll
// RUN: %FileCheck -check-prefix ENGINE %s < %t/Engine.ll

// RUN: %target-swift-frontend %t/Main.swift -I %t/Modules -module-name Main -enable-experimental-feature Embedded -wmo -O -emit-ir -o %t/Main.ll
// RUN: %FileCheck -check-prefix MAIN %s < %t/Main.ll

// REQUIRES: swift_in_compiler
// REQUIRES: swift_feature_Embedded

// The defining module still owns the getter's symbol.
// ENGINE: define {{.*}}@"$e6Engine6ObjectC9classNames12StaticStringVvgZ"

// MAIN-NOT: @"$e6Engine6ObjectC9classNames12StaticStringVvgZ" = {{.*}}alias
// MAIN-NOT: = {{.*}}alias {{.*}}@_swift_dead_method_stub

//--- Engine.swift
open class Object {
  public init() {}
  open class var className: StaticString { "Object" }
}

public func objectName() -> StaticString { Object.className }

//--- Main.swift
import Engine

print(objectName())
