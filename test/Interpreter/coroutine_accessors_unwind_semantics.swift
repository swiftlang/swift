// What a coroutine accessor does when its caller aborts the access (because
// the access scope throws) is decided by how the accessor is spelled:
// `_read`/`_modify` skip the code after the `yield`, while `yielding borrow`/
// `yielding mutate` run it.  This holds for every coroutine ABI and every way
// of calling the accessor, with or without inlining.

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// Old ABI across the resilience boundary (deployment target before the new
// ABI is available).
// RUN: %target-build-swift-dylib(%t/old-Onone/%target-library-name(Library)) \
// RUN:     -Onone -enable-library-evolution -module-name Library \
// RUN:     -emit-module -emit-module-path %t/old-Onone/Library.swiftmodule \
// RUN:     -enable-experimental-feature CoroutineAccessors %t/Library.swift
// RUN: %target-build-swift -Onone -I %t/old-Onone -L %t/old-Onone -lLibrary \
// RUN:     -enable-experimental-feature CoroutineAccessors \
// RUN:     %t/main.swift -o %t/old-Onone/main %target-rpath(%t/old-Onone)
// RUN: %target-codesign %t/old-Onone/main %t/old-Onone/%target-library-name(Library)
// RUN: %target-run %t/old-Onone/main %t/old-Onone/%target-library-name(Library) | %FileCheck %s

// RUN: %target-build-swift-dylib(%t/old-O/%target-library-name(Library)) \
// RUN:     -O -enable-library-evolution -module-name Library \
// RUN:     -emit-module -emit-module-path %t/old-O/Library.swiftmodule \
// RUN:     -enable-experimental-feature CoroutineAccessors %t/Library.swift
// RUN: %target-build-swift -O -I %t/old-O -L %t/old-O -lLibrary \
// RUN:     -enable-experimental-feature CoroutineAccessors \
// RUN:     %t/main.swift -o %t/old-O/main %target-rpath(%t/old-O)
// RUN: %target-codesign %t/old-O/main %t/old-O/%target-library-name(Library)
// RUN: %target-run %t/old-O/main %t/old-O/%target-library-name(Library) | %FileCheck %s

// New ABI across the resilience boundary.
// RUN: %target-build-swift-dylib(%t/new-Onone/%target-library-name(Library)) \
// RUN:     -target %target-future-triple \
// RUN:     -Onone -enable-library-evolution -module-name Library \
// RUN:     -emit-module -emit-module-path %t/new-Onone/Library.swiftmodule \
// RUN:     -enable-experimental-feature CoroutineAccessors %t/Library.swift
// RUN: %target-build-swift -target %target-future-triple \
// RUN:     -Onone -I %t/new-Onone -L %t/new-Onone -lLibrary \
// RUN:     -enable-experimental-feature CoroutineAccessors \
// RUN:     %t/main.swift -o %t/new-Onone/main %target-rpath(%t/new-Onone)
// RUN: %target-codesign %t/new-Onone/main %t/new-Onone/%target-library-name(Library)
// RUN: %target-run %t/new-Onone/main %t/new-Onone/%target-library-name(Library) | %FileCheck %s

// RUN: %target-build-swift-dylib(%t/new-O/%target-library-name(Library)) \
// RUN:     -target %target-future-triple \
// RUN:     -O -enable-library-evolution -module-name Library \
// RUN:     -emit-module -emit-module-path %t/new-O/Library.swiftmodule \
// RUN:     -enable-experimental-feature CoroutineAccessors %t/Library.swift
// RUN: %target-build-swift -target %target-future-triple \
// RUN:     -O -I %t/new-O -L %t/new-O -lLibrary \
// RUN:     -enable-experimental-feature CoroutineAccessors \
// RUN:     %t/main.swift -o %t/new-O/main %target-rpath(%t/new-O)
// RUN: %target-codesign %t/new-O/main %t/new-O/%target-library-name(Library)
// RUN: %target-run %t/new-O/main %t/new-O/%target-library-name(Library) | %FileCheck %s

// REQUIRES: executable_test
// REQUIRES: swift_feature_CoroutineAccessors
// UNSUPPORTED: use_os_stdlib
// UNSUPPORTED: back_deployment_runtime

//--- Library.swift

public protocol HasValue {
  var value: Int { get set }
}

public struct OldStruct: HasValue {
  var stored = 0
  public init() {}
  public var value: Int {
    _read { yield stored; print("OldStruct read post") }
    _modify { yield &stored; print("OldStruct modify post") }
  }
}

public struct NewStruct: HasValue {
  var stored = 0
  public init() {}
  public var value: Int {
    yielding borrow { yield stored; print("NewStruct borrow post") }
    yielding mutate { yield &stored; print("NewStruct mutate post") }
  }
}

open class Base {
  var stored = 0
  public init() {}
  open var value: Int {
    get { stored }
    _modify { yield &stored; print("Base modify post") }
  }
}

open class NewBase {
  var stored = 0
  public init() {}
  open var value: Int {
    get { stored }
    yielding mutate { yield &stored; print("NewBase mutate post") }
  }
}

public final class OldOverride: NewBase {
  public override var value: Int {
    get { stored }
    _modify { yield &stored; print("OldOverride modify post") }
  }
}

public final class NewOverride: Base {
  public override var value: Int {
    get { stored }
    yielding mutate { yield &stored; print("NewOverride mutate post") }
  }
}

//--- main.swift

import Library

struct E: Error {}
func fail(_ x: inout Int) throws { x += 1; throw E() }

func direct() {
  var o = OldStruct()
  do { try fail(&o.value) } catch {}
  print("direct old done")
  var n = NewStruct()
  do { try fail(&n.value) } catch {}
  print("direct new done")
}

func generic<T: HasValue>(_ t: inout T) {
  do { try fail(&t.value) } catch {}
}

func existential(_ e: inout any HasValue) {
  do { try fail(&e.value) } catch {}
}

func vtable(_ b: Base) {
  do { try fail(&b.value) } catch {}
}

func vtable(_ b: NewBase) {
  do { try fail(&b.value) } catch {}
}

direct()
// CHECK-NOT:   OldStruct modify post
// CHECK:       direct old done
// CHECK-NEXT:  NewStruct mutate post
// CHECK-NEXT:  direct new done

var o = OldStruct()
generic(&o)
print("generic old done")
// CHECK-NEXT:  generic old done
var n = NewStruct()
generic(&n)
print("generic new done")
// CHECK-NEXT:  NewStruct mutate post
// CHECK-NEXT:  generic new done

var eo: any HasValue = OldStruct()
existential(&eo)
print("existential old done")
// CHECK-NEXT:  existential old done
var en: any HasValue = NewStruct()
existential(&en)
print("existential new done")
// CHECK-NEXT:  NewStruct mutate post
// CHECK-NEXT:  existential new done

vtable(Base())
print("vtable old done")
// CHECK-NEXT:  vtable old done
vtable(NewBase())
print("vtable new done")
// CHECK-NEXT:  NewBase mutate post
// CHECK-NEXT:  vtable new done

// An override decides for itself, whatever the overridden accessor's spelling.
vtable(NewOverride() as Base)
print("override new done")
// CHECK-NEXT:  NewOverride mutate post
// CHECK-NEXT:  override new done
vtable(OldOverride() as NewBase)
print("override old done")
// CHECK-NEXT:  override old done

// Accessors in this module, which -O inlines.
struct LocalOld {
  var stored = 0
  var value: Int {
    get { stored }
    _modify { yield &stored; print("LocalOld modify post") }
  }
}
struct LocalNew {
  var stored = 0
  var value: Int {
    get { stored }
    yielding mutate { yield &stored; print("LocalNew mutate post") }
  }
}

@inline(never) func local(_ succeed: Bool) {
  var lo = LocalOld()
  var ln = LocalNew()
  do {
    if succeed { try ok(&lo.value) } else { try fail(&lo.value) }
  } catch {}
  do {
    if succeed { try ok(&ln.value) } else { try fail(&ln.value) }
  } catch {}
  print("local done \(lo.stored) \(ln.stored)")
}
func ok(_ x: inout Int) throws { x += 1 }

local(false)
// CHECK-NEXT:  LocalNew mutate post
// CHECK-NEXT:  local done 1 1
local(true)
// CHECK-NEXT:  LocalOld modify post
// CHECK-NEXT:  LocalNew mutate post
// CHECK-NEXT:  local done 1 1

// Without a throw, every accessor finishes.
var ok = OldStruct()
ok.value += 1
// CHECK-NEXT:  OldStruct modify post
var nk = NewStruct()
nk.value += 1
// CHECK-NEXT:  NewStruct mutate post
