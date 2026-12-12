// Type metadata in Embedded Swift is not unique: the defining module and
// every importing module can each emit their own copy of a type's metadata.
// Casts and metatype comparisons must still treat those copies as the same
// type (rdar://185587733).

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// RUN: %target-swift-frontend -enable-experimental-feature Embedded -c -I%t -parse-as-library %t/Lib.swift -o %t/Lib.o -emit-module -emit-module-path %t/Lib.swiftmodule
// RUN: %target-swift-frontend -enable-experimental-feature Embedded -c -I%t %t/Main.swift -o %t/Main.o
// RUN: %target-embedded-link %target-clang-resource-dir-opt %t/Main.o %t/Lib.o -o %t/a.out
// RUN: %target-run %t/a.out | %FileCheck %s

// RUN: %target-swift-frontend -O -enable-experimental-feature Embedded -c -I%t -parse-as-library %t/Lib.swift -module-name Lib -o %t/Lib-O.o -emit-module -emit-module-path %t/O/Lib.swiftmodule
// RUN: %target-swift-frontend -O -enable-experimental-feature Embedded -c -I%t/O %t/Main.swift -o %t/Main-O.o
// RUN: %target-embedded-link %target-clang-resource-dir-opt %t/Main-O.o %t/Lib-O.o -o %t/a-O.out
// RUN: %target-run %t/a-O.out | %FileCheck %s

// REQUIRES: executable_test
// REQUIRES: swift_feature_Embedded

//--- Lib.swift

public protocol P: AnyObject {}

public class Base: P {
  public init() {}
}

public final class Derived: Base {}

public struct S {
  public var x: Int
  public init(x: Int) { self.x = x }
}

public struct G<T> {
  public var t: T
  public init(_ t: T) { self.t = t }
}

// Stored inline, so destroying it twice prints twice.
public struct Tracker: ~Copyable {
  let name: StaticString
  public init(_ name: StaticString) { self.name = name }
  deinit { print(name) }
}

// A failing initializer destroys its own initialized ivars and, as it fails
// before `super.init`, deallocates the partially initialized object, which
// destroys only the ivars of the subclasses of `FailableMid`. The initializer
// is only emitted here, so it passes this module's copy of `FailableMid`'s
// metadata, while a subclass defined in another module refers to that module's
// copy as its superclass.
open class FailableBase {
  public init() {}
}

open class FailableMid: FailableBase {
  var tracker: Tracker
  @export(interface)
  public init?(fail: Bool) {
    tracker = Tracker("deinit mid")
    if fail { return nil }
    super.init()
  }
}

@inline(never)
public func makeBase() -> any P { Base() }

@inline(never)
public func makeDerived() -> any P { Derived() }

@inline(never)
public func makeS() -> Any { S(x: 42) }

@inline(never)
public func makeOptionalS() -> Any { Optional(S(x: 7)) as Any }

@inline(never)
public func makeG() -> Any { G(5) }

@inline(never)
public func makeTuple() -> Any { (1, 2) }

@inline(never)
public func typeOfS() -> Any.Type { S.self }

@inline(never)
public func typeOfG() -> Any.Type { G<Int>.self }

@inline(never)
public func typeOfTuple() -> Any.Type { (Int, Int).self }

@inline(never)
public func typeOfDerived(_ p: any P) -> Any.Type { type(of: p) }

//--- Main.swift

import Lib

@inline(never)
func check(_ cond: Bool, _ msg: StaticString) {
  print(msg, terminator: "")
  print(cond ? ": ok" : ": FAIL")
}

// Casts of class instances created in Lib to classes from Lib.
check(makeBase() is Base, "class is")
check((makeBase() as? Base) != nil, "class as?")
check(makeDerived() is Derived, "final class is")
check(makeDerived() is Base, "subclass is")
check((makeDerived() as? Base) != nil, "subclass as?")
check(!(makeBase() is Derived), "superclass is not subclass")

// Casts of values created in Lib to value types from Lib.
check((makeS() as? S)?.x == 42, "struct as?")
check((makeOptionalS() as? S)?.x == 7, "optional payload as?")
check((makeG() as? G<Int>)?.t == 5, "generic struct as?")
check((makeTuple() as? (Int, Int))?.1 == 2, "tuple as?")

// Partial deallocation of a Main subclass of a Lib class whose initializer
// fails: only the subclass ivars are initialized and destroyed.
final class FailableSub: FailableMid {
  var subTracker = Tracker("deinit sub")
  init?() { super.init(fail: true) }
}
check(FailableSub() == nil, "failing init")

// Metatype comparisons.
check(typeOfS() == S.self, "struct metatype ==")
check(typeOfG() == G<Int>.self, "generic metatype ==")
check(typeOfTuple() == (Int, Int).self, "tuple metatype ==")
check(typeOfDerived(makeDerived()) == Derived.self, "class metatype ==")
check(typeOfS() != G<Int>.self, "different metatypes !=")

// CHECK: class is: ok
// CHECK-NEXT: class as?: ok
// CHECK-NEXT: final class is: ok
// CHECK-NEXT: subclass is: ok
// CHECK-NEXT: subclass as?: ok
// CHECK-NEXT: superclass is not subclass: ok
// CHECK-NEXT: struct as?: ok
// CHECK-NEXT: optional payload as?: ok
// CHECK-NEXT: generic struct as?: ok
// CHECK-NEXT: tuple as?: ok
// CHECK-NEXT: deinit mid
// CHECK-NEXT: deinit sub
// CHECK-NEXT: failing init: ok
// CHECK-NEXT: struct metatype ==: ok
// CHECK-NEXT: generic metatype ==: ok
// CHECK-NEXT: tuple metatype ==: ok
// CHECK-NEXT: class metatype ==: ok
// CHECK-NEXT: different metatypes !=: ok
