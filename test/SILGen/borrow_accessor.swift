// FIXME: unexpected error diagnostic under opaque values
// RUN: not %target-swift-emit-silgen-ossa -o /dev/null -enable-sil-opaque-values %s

// RUN:%target-swift-frontend -emit-silgen %s | %FileCheck %s
// RUN:%target-swift-frontend -c %s -Xllvm -sil-print-after=SILGenCleanup 2>&1 | %FileCheck %s --check-prefixes=CHECK-SIL


public final class Klass {
  let id: Int = 0
}

public struct NC : ~Copyable {}

func use(_ t: Klass) {}

func use(_ t: borrowing NC) {}

public struct S {
  var _k = Klass()

  var k: Klass {
    borrow {
      return _k
    }
    mutate {
      return &_k
    }
  }
}

let global_int = 0
let global_klass = Klass()
let global_wrapper = Wrapper()
let global_nc = NC()
let global_ncwrapper = NCWrapper()
let global_generic: AnyObject = Klass()

public struct Wrapper {
  var _k = Klass()
  var _s = S()
  var _id = 0

  var id: Int {
    borrow {
      return _id
    }
    mutate {
      return &_id
    }
  }

  var s: S {
    borrow {
      return _s
    }
    mutate {
      return &_s
    }
  }

  var k: Klass {
    borrow {
      return _k
    }
    mutate {
      return &_k
    }
  }

  var nested_borrow1: Klass {
    borrow {
      return _s.k
    }
    mutate {
      return &s._k
    }
  }

  var nested_borrow2: Klass {
    borrow {
      return k
    }
    mutate {
      return &_k
    }
  }

  subscript(index: Int) -> Klass {
    borrow {
      return _k
    }
    mutate {
      return &_k
    }
  }

  var nested_subscript: Klass {
    borrow {
      return self[0]
    }
    mutate {
      return &self[0]
    }
  }

  var k_ownership_modifier: Klass {
    borrowing borrow {
      return _k
    }
    mutating mutate {
      return &_k
    }
  }

  var id_ownership_modifier: Int {
    borrowing borrow {
      return _id
    }
    mutating mutate {
      return &_id
    }
  }

  var global_int_prop: Int {
    borrow {
      return global_int
    }
  }

  var global_k1: Klass {
    borrow {
      return global_klass
    }
  }

  var global_k2: Klass {
    borrow {
      return global_wrapper._k
    }
  }

  var global_k3: Klass {
    borrow {
      return global_wrapper.k
    }
  }

  var global_k4: AnyObject {
    borrow {
      return global_generic
    }
  }

  var class_let: Int {
    borrow {
      return _k.id
    }
  }
}

public struct SimpleWrapper<T> {
  var _prop: T

  var prop: T {
    borrow {
      return _prop
    }
    mutate {
      return &_prop
    }
  }
}

public struct GenWrapper<T> {
  var _prop: T
  var _w: SimpleWrapper<T>
  var _k: Klass
  var _s: S
  var _id: Int

  var id: Int {
    borrow {
      return _id
    }
    mutate {
      return &_id
    }
  }

  public var prop: T {
    borrow {
      return _prop
    }
    mutate {
      return &_prop
    }
  }

  var s: S {
    borrow {
      return _s
    }
    mutate {
      return &_s
    }
  }

  var k: Klass {
    borrow {
      return _k
    }
    mutate {
      return &_k
    }
  }

  var nested_prop1: T {
    borrow {
      return _w.prop
    }
    mutate {
      return &_w.prop
    }
  }

  var nested_prop2: T {
    borrow {
      return prop
    }
    mutate {
      return &prop
    }
  }

  var nested_k1: Klass {
    borrow {
      return _s.k
    }
    mutate {
      return &_s.k
    }
  }

  var nested_k2: Klass {
    borrow {
      return s.k
    }
    mutate {
      return &s.k
    }
  }

  subscript(index: Int) -> T {
    borrow {
      return _prop
    }
    mutate {
      return &_prop
    }
  }

  var nested_subscript: T {
    borrow {
      return self[0]
    }
    mutate {
      return &self[0]
    }
  }

  var prop_ownership_modifier: T {
    borrowing borrow {
      return _prop
    }
    mutating mutate {
      return &_prop
    }
  }

  var global_k1: Klass {
    borrow {
      return global_klass
    }
  }

  var global_k2: Klass {
    borrow {
      return global_wrapper._k
    }
  }

  var global_k3: Klass {
    borrow {
      return global_wrapper.k
    }
  }
}

public struct NCS: ~Copyable {
  var _nc = NC()

  var nc: NC {
    borrow {
      return _nc
    }
    mutate {
      return &_nc
    }
  }
}

public struct NCWrapper: ~Copyable {
  var _nc = NC()
  var _s = NCS()

  var nc: NC {
    borrow {
      return _nc
    }
    mutate {
      return &_nc
    }
  }

  var nested1: NC {
    borrow {
      return _s.nc
    }
    mutate {
      return &_s.nc
    }
  }

  var nested2: NC {
    borrow {
      return nc
    }
    mutate {
      return &nc
    }
  }

  subscript(index: Int) -> NC {
    borrow {
      return _nc
    }
    mutate {
      return &_nc
    }
  }

  var nested_subscript: NC {
    borrow {
      return self[0]
    }
    mutate {
      return &self[0]
    }
  }

  var nc_ownership_modifier: NC {
    borrowing borrow {
      return _nc
    }
    mutating mutate {
      return &_nc
    }
  }

  var global_nc1: NC {
    borrow {
      return global_nc
    }
  }

  var global_nc2: NC {
    borrow {
      return global_ncwrapper._nc
    }
  }

  var global_nc3: NC {
    borrow {
      return global_ncwrapper.nc
    }
  }
}

public struct SimpleNCWrapper<T : ~Copyable> : ~Copyable {
  var _prop: T

  var prop: T {
    borrow {
      return _prop
    }
    mutate {
      return &_prop
    }
  }
}

public struct GenNCWrapper<T : ~Copyable> : ~Copyable {
  var _prop: T
  var _w: SimpleNCWrapper<T>
  var _nc: NC
  var _ncw: NCWrapper

  public var prop: T {
    borrow {
      return _prop
    }
    mutate {
      return &_prop
    }
  }

  var nc: NC {
    borrow {
      return _nc
    }
    mutate {
      return &_nc
    }
  }

  var ncw: NCWrapper {
    borrow {
      return _ncw
    }
    mutate {
      return &_ncw
    }
  }

  var nested_prop1: T {
    borrow {
      return _w.prop
    }
    mutate {
      return &_w.prop
    }
  }

  var nested_prop2: T {
    borrow {
      return prop
    }
    mutate {
      return &prop
    }
  }

  var nested_nc1: NC {
    borrow {
      return _ncw.nc
    }
    mutate {
      return &_ncw.nc
    }
  }

  var nested_nc2: NC {
    borrow {
      return ncw.nc
    }
    mutate {
      return &ncw.nc
    }
  }

  subscript(index: Int) -> T {
    borrow {
      return _prop
    }
    mutate {
      return &_prop
    }
  }

  var nested_subscript: T {
    borrow {
      return self[0]
    }
    mutate {
      return &self[0]
    }
  }
}

// CHECK: sil hidden [ossa] @$s15borrow_accessor7WrapperV1sAA1SVvb : $@convention(method) (@guaranteed Wrapper) -> @guaranteed S {
// CHECK: bb0([[REG0:%.*]] : @guaranteed $Wrapper):
// CHECK:   debug_value [[REG0]], let, name "self", argno 1
// CHECK:   [[REG2:%.*]] = struct_extract [[REG0]], #Wrapper._s
// CHECK:   return [[REG2]]
// CHECK: }

// CHECK: sil hidden [ossa] @$s15borrow_accessor7WrapperV1sAA1SVvz : $@convention(method) (@inout Wrapper) -> @inout S {
// CHECK:bb0([[REG0:%.*]] : $*Wrapper):
// CHECK:  debug_value [[REG0]], var, name "self", argno 1, expr op_deref
// CHECK:  [[REG2:%.*]] = struct_element_addr [[REG0]], #Wrapper._s
// CHECK:  return [[REG2]]
// CHECK: }

// CHECK: sil hidden [ossa] @$s15borrow_accessor7WrapperV1kAA5KlassCvb : $@convention(method) (@guaranteed Wrapper) -> @guaranteed Klass {
// CHECK: bb0([[REG0:%.*]] : @guaranteed $Wrapper):
// CHECK:   debug_value [[REG0]], let, name "self", argno 1
// CHECK:   [[REG2:%.*]] = struct_extract [[REG0]], #Wrapper._k
// CHECK:   return [[REG2]]
// CHECK: }

// CHECK: sil hidden [ossa] @$s15borrow_accessor7WrapperV1kAA5KlassCvz : $@convention(method) (@inout Wrapper) -> @inout Klass {
// CHECK:bb0([[REG0:%.*]] : $*Wrapper):
// CHECK:  debug_value [[REG0]], var, name "self", argno 1, expr op_deref
// CHECK:  [[REG2:%.*]] = struct_element_addr [[REG0]], #Wrapper._k
// CHECK:  return [[REG2]]
// CHECK: }

// CHECK: sil hidden [ossa] @$s15borrow_accessor7WrapperV14nested_borrow1AA5KlassCvb : $@convention(method) (@guaranteed Wrapper) -> @guaranteed Klass {
// CHECK: bb0([[REG0:%.*]] : @guaranteed $Wrapper):
// CHECK:   debug_value [[REG0]], let, name "self", argno 1
// CHECK:   [[REG2:%.*]] = struct_extract [[REG0]], #Wrapper._s
// CHECK:   [[REG3:%.*]] = function_ref @$s15borrow_accessor1SV1kAA5KlassCvb : $@convention(method) (@guaranteed S) -> @guaranteed Klass
// CHECK:   [[REG4:%.*]] = apply [[REG3]]([[REG2]]) : $@convention(method) (@guaranteed S) -> @guaranteed Klass
// CHECK:   [[REG5:%.*]] = unchecked_ownership [[REG4]]
// CHECK:   end_borrow [[REG4]]
// CHECK:   return [[REG5]]
// CHECK: }

// CHECK: sil hidden [ossa] @$s15borrow_accessor7WrapperV14nested_borrow1AA5KlassCvz : $@convention(method) (@inout Wrapper) -> @inout Klass {
// CHECK:bb0([[REG0:%.*]] : $*Wrapper):
// CHECK:  debug_value [[REG0]], var, name "self", argno 1, expr op_deref
// CHECK:  [[REG2:%.*]] = function_ref @$s15borrow_accessor7WrapperV1sAA1SVvz : $@convention(method) (@inout Wrapper) -> @inout S
// CHECK:  [[REG3:%.*]] = apply [[REG2]]([[REG0]]) : $@convention(method) (@inout Wrapper) -> @inout S
// CHECK:  [[REG4:%.*]] = struct_element_addr [[REG3]], #S._k
// CHECK:  return [[REG4]]
// CHECK: }

// CHECK: sil hidden [ossa] @$s15borrow_accessor7WrapperV14nested_borrow2AA5KlassCvb : $@convention(method) (@guaranteed Wrapper) -> @guaranteed Klass {
// CHECK: bb0([[REG0:%.*]] : @guaranteed $Wrapper):
// CHECK:   debug_value [[REG0]], let, name "self", argno 1
// CHECK:   [[REG2:%.*]] = function_ref @$s15borrow_accessor7WrapperV1kAA5KlassCvb : $@convention(method) (@guaranteed Wrapper) -> @guaranteed Klass
// CHECK:   [[REG3:%.*]] = apply [[REG2]]([[REG0]]) : $@convention(method) (@guaranteed Wrapper) -> @guaranteed Klass
// CHECK:   [[REG4:%.*]] = unchecked_ownership [[REG3]]
// CHECK:   end_borrow [[REG3]]
// CHECK:   return [[REG4]]
// CHECK: }

// CHECK: sil hidden [ossa] @$s15borrow_accessor7WrapperV14nested_borrow2AA5KlassCvz : $@convention(method) (@inout Wrapper) -> @inout Klass {
// CHECK:bb0([[REG0:%.*]] : $*Wrapper):
// CHECK:  debug_value [[REG0]], var, name "self", argno 1, expr op_deref
// CHECK:  [[REG2:%.*]] = struct_element_addr [[REG0]], #Wrapper._k
// CHECK:  return [[REG2]]
// CHECK: }

// CHECK: sil hidden [ossa] @$s15borrow_accessor7WrapperVyAA5KlassCSicib : $@convention(method) (Int, @guaranteed Wrapper) -> @guaranteed Klass {
// CHECK: bb0([[REG0:%.*]] : $Int, [[REG1:%.*]] : @guaranteed $Wrapper):
// CHECK:   debug_value [[REG0]], let, name "index", argno 1
// CHECK:   debug_value [[REG1]], let, name "self", argno 2
// CHECK:   [[REG4:%.*]] = struct_extract [[REG1]], #Wrapper._k
// CHECK:   return [[REG4]]
// CHECK: }

// CHECK: sil hidden [ossa] @$s15borrow_accessor7WrapperVyAA5KlassCSiciz : $@convention(method) (Int, @inout Wrapper) -> @inout Klass {
// CHECK:bb0([[REG0:%.*]] : $Int, [[REG1:%.*]] : $*Wrapper):
// CHECK:  debug_value [[REG0]], let, name "index", argno 1
// CHECK:  debug_value [[REG1]], var, name "self", argno 2, expr op_deref
// CHECK:  [[REG4:%.*]] = struct_element_addr [[REG1]], #Wrapper._k
// CHECK:  return [[REG4]]
// CHECK: }

// CHECK: sil hidden [ossa] @$s15borrow_accessor7WrapperV16nested_subscriptAA5KlassCvb : $@convention(method) (@guaranteed Wrapper) -> @guaranteed Klass {
// CHECK: bb0([[REG0:%.*]] : @guaranteed $Wrapper):
// CHECK:   debug_value [[REG0]], let, name "self", argno 1
// CHECK:   [[REG2:%.*]] = integer_literal $Builtin.IntLiteral, 0
// CHECK:   [[REG3:%.*]] = metatype $@thin Int.Type
// CHECK:   [[REG4:%.*]] = function_ref @$sSi22_builtinIntegerLiteralSiBI_tcfC : $@convention(method) (Builtin.IntLiteral, @thin Int.Type) -> Int
// CHECK:   [[REG5:%.*]] = apply [[REG4]]([[REG2]], [[REG3]]) : $@convention(method) (Builtin.IntLiteral, @thin Int.Type) -> Int
// CHECK:   [[REG6:%.*]] = function_ref @$s15borrow_accessor7WrapperVyAA5KlassCSicib : $@convention(method) (Int, @guaranteed Wrapper) -> @guaranteed Klass
// CHECK:   [[REG7:%.*]] = apply [[REG6]]([[REG5]], [[REG0]]) : $@convention(method) (Int, @guaranteed Wrapper) -> @guaranteed Klass
// CHECK:   [[REG8:%.*]] = unchecked_ownership [[REG7]]
// CHECK:   end_borrow [[REG7]]
// CHECK:   return [[REG8]]
// CHECK: }

// CHECK: sil hidden [ossa] @$s15borrow_accessor7WrapperV16nested_subscriptAA5KlassCvz : $@convention(method) (@inout Wrapper) -> @inout Klass {
// CHECK:bb0([[REG0:%.*]] : $*Wrapper):
// CHECK:  debug_value [[REG0]], var, name "self", argno 1, expr op_deref
// CHECK:  [[REG2:%.*]] = integer_literal $Builtin.IntLiteral, 0
// CHECK:  [[REG3:%.*]] = metatype $@thin Int.Type
// CHECK:  [[REG4:%.*]] = function_ref @$sSi22_builtinIntegerLiteralSiBI_tcfC : $@convention(method) (Builtin.IntLiteral, @thin Int.Type) -> Int
// CHECK:  [[REG5:%.*]] = apply [[REG4]]([[REG2]], [[REG3]]) : $@convention(method) (Builtin.IntLiteral, @thin Int.Type) -> Int
// CHECK:  [[REG6:%.*]] = function_ref @$s15borrow_accessor7WrapperVyAA5KlassCSiciz : $@convention(method) (Int, @inout Wrapper) -> @inout Klass
// CHECK:  [[REG7:%.*]] = apply [[REG6]]([[REG5]], [[REG0]]) : $@convention(method) (Int, @inout Wrapper) -> @inout Klass
// CHECK:  return [[REG7]]
// CHECK: }

// CHECK: sil [ossa] @$s15borrow_accessor10GenWrapperV4propxvb : $@convention(method) <T> (@in_guaranteed GenWrapper<T>) -> @guaranteed_address T {
// CHECK: bb0([[REG0:%.*]] : $*GenWrapper<T>):
// CHECK:   debug_value [[REG0]], let, name "self", argno 1, expr op_deref
// CHECK:   [[REG2:%.*]] = struct_element_addr [[REG0]], #GenWrapper._prop
// CHECK:   return [[REG2]]
// CHECK: }

// CHECK: sil [ossa] @$s15borrow_accessor10GenWrapperV4propxvz : $@convention(method) <T> (@inout GenWrapper<T>) -> @inout T {
// CHECK:bb0([[REG0:%.*]] : $*GenWrapper<T>):
// CHECK:  debug_value [[REG0]], var, name "self", argno 1, expr op_deref
// CHECK:  [[REG2:%.*]] = struct_element_addr [[REG0]], #GenWrapper._prop
// CHECK:  return [[REG2]]
// CHECK: }

// CHECK: sil hidden [ossa] @$s15borrow_accessor10GenWrapperV1sAA1SVvb : $@convention(method) <T> (@in_guaranteed GenWrapper<T>) -> @guaranteed S {
// CHECK: bb0([[REG0:%.*]] : $*GenWrapper<T>):
// CHECK:   debug_value [[REG0]], let, name "self", argno 1, expr op_deref
// CHECK:   [[REG2:%.*]] = struct_element_addr [[REG0]], #GenWrapper._s
// CHECK:   [[REG3:%.*]] = load_borrow [[REG2]]
// CHECK:   [[REG4:%.*]] = unchecked_ownership [[REG3]]
// CHECK:   end_borrow [[REG3]]
// CHECK:   return [[REG4]]
// CHECK: }

// CHECK-SIL: sil hidden [ossa] @$s15borrow_accessor10GenWrapperV1sAA1SVvb : $@convention(method) <T> (@in_guaranteed GenWrapper<T>) -> @guaranteed S {
// CHECK-SIL: bb0([[REG0:%.*]] : $*GenWrapper<T>):
// CHECK-SIL:   debug_value [[REG0]], let, name "self", argno 1, expr op_deref
// CHECK-SIL:   [[REG2:%.*]] = struct_element_addr [[REG0]], #GenWrapper._s
// CHECK-SIL:   [[REG3:%.*]] = load_borrow [[REG2]]
// CHECK-SIL:   return_borrow [[REG3]] from_scopes ([[REG3]])
// CHECK-SIL: }

// CHECK: sil hidden [ossa] @$s15borrow_accessor10GenWrapperV1sAA1SVvz : $@convention(method) <T> (@inout GenWrapper<T>) -> @inout S {
// CHECK:bb0([[REG0:%.*]] : $*GenWrapper<T>):
// CHECK:  debug_value [[REG0]], var, name "self", argno 1, expr op_deref
// CHECK:  [[REG2:%.*]] = struct_element_addr [[REG0]], #GenWrapper._s
// CHECK:  return [[REG2]]
// CHECK: }

// CHECK: sil hidden [ossa] @$s15borrow_accessor10GenWrapperV1kAA5KlassCvb : $@convention(method) <T> (@in_guaranteed GenWrapper<T>) -> @guaranteed Klass {
// CHECK: bb0([[REG0:%.*]] : $*GenWrapper<T>):
// CHECK:   debug_value [[REG0]], let, name "self", argno 1, expr op_deref
// CHECK:   [[REG2:%.*]] = struct_element_addr [[REG0]], #GenWrapper._k
// CHECK:   [[REG3:%.*]] = load_borrow [[REG2]]
// CHECK:   [[REG4:%.*]] = unchecked_ownership [[REG3]]
// CHECK:   end_borrow [[REG3]]
// CHECK:   return [[REG4]]
// CHECK: }

// CHECK-SIL: sil hidden [ossa] @$s15borrow_accessor10GenWrapperV1kAA5KlassCvb : $@convention(method) <T> (@in_guaranteed GenWrapper<T>) -> @guaranteed Klass {
// CHECK-SIL: bb0([[REG0:%.*]] : $*GenWrapper<T>):
// CHECK-SIL:   debug_value [[REG0]], let, name "self", argno 1, expr op_deref
// CHECK-SIL:   [[REG2:%.*]] = struct_element_addr [[REG0]], #GenWrapper._k
// CHECK-SIL:   [[REG3:%.*]] = load_borrow [[REG2]]
// CHECK-SIL:   return_borrow [[REG3]] from_scopes ([[REG3]])
// CHECK-SIL: }

// CHECK: sil hidden [ossa] @$s15borrow_accessor10GenWrapperV1kAA5KlassCvz : $@convention(method) <T> (@inout GenWrapper<T>) -> @inout Klass {
// CHECK:bb0([[REG0:%.*]] : $*GenWrapper<T>):
// CHECK:  debug_value [[REG0]], var, name "self", argno 1, expr op_deref
// CHECK:  [[REG2:%.*]] = struct_element_addr [[REG0]], #GenWrapper._k
// CHECK:  return [[REG2]]
// CHECK: }

// CHECK: sil hidden [ossa] @$s15borrow_accessor10GenWrapperV12nested_prop1xvb : $@convention(method) <T> (@in_guaranteed GenWrapper<T>) -> @guaranteed_address T {
// CHECK: bb0([[REG0:%.*]] : $*GenWrapper<T>):
// CHECK:   debug_value [[REG0]], let, name "self", argno 1, expr op_deref
// CHECK:   [[REG2:%.*]] = struct_element_addr [[REG0]], #GenWrapper._w
// CHECK:   [[REG3:%.*]] = function_ref @$s15borrow_accessor13SimpleWrapperV4propxvb : $@convention(method) <τ_0_0> (@in_guaranteed SimpleWrapper<τ_0_0>) -> @guaranteed_address τ_0_0
// CHECK:   [[REG4:%.*]] = apply [[REG3]]<T>([[REG2]]) : $@convention(method) <τ_0_0> (@in_guaranteed SimpleWrapper<τ_0_0>) -> @guaranteed_address τ_0_0
// CHECK:   return [[REG4]]
// CHECK: }

// CHECK: sil hidden [ossa] @$s15borrow_accessor10GenWrapperV12nested_prop1xvz : $@convention(method) <T> (@inout GenWrapper<T>) -> @inout T {
// CHECK:bb0([[REG0:%.*]] : $*GenWrapper<T>):
// CHECK:  debug_value [[REG0]], var, name "self", argno 1, expr op_deref
// CHECK:  [[REG2:%.*]] = struct_element_addr [[REG0]], #GenWrapper._w
// CHECK:  [[REG3:%.*]] = function_ref @$s15borrow_accessor13SimpleWrapperV4propxvz : $@convention(method) <τ_0_0> (@inout SimpleWrapper<τ_0_0>) -> @inout τ_0_0
// CHECK:  [[REG4:%.*]] = apply [[REG3]]<T>([[REG2]]) : $@convention(method) <τ_0_0> (@inout SimpleWrapper<τ_0_0>) -> @inout τ_0_0
// CHECK:  return [[REG4]]
// CHECK: }

// CHECK: sil hidden [ossa] @$s15borrow_accessor10GenWrapperV12nested_prop2xvb : $@convention(method) <T> (@in_guaranteed GenWrapper<T>) -> @guaranteed_address T {
// CHECK: bb0([[REG0:%.*]] : $*GenWrapper<T>):
// CHECK:   debug_value [[REG0]], let, name "self", argno 1, expr op_deref
// CHECK:   [[REG2:%.*]] = function_ref @$s15borrow_accessor10GenWrapperV4propxvb : $@convention(method) <τ_0_0> (@in_guaranteed GenWrapper<τ_0_0>) -> @guaranteed_address τ_0_0
// CHECK:   [[REG3:%.*]] = apply [[REG2]]<T>([[REG0]]) : $@convention(method) <τ_0_0> (@in_guaranteed GenWrapper<τ_0_0>) -> @guaranteed_address τ_0_0
// CHECK:   return [[REG3]]
// CHECK: }

// CHECK: sil hidden [ossa] @$s15borrow_accessor10GenWrapperV9nested_k1AA5KlassCvb : $@convention(method) <T> (@in_guaranteed GenWrapper<T>) -> @guaranteed Klass {
// CHECK: bb0([[REG0:%.*]] : $*GenWrapper<T>):
// CHECK:   debug_value [[REG0]], let, name "self", argno 1, expr op_deref
// CHECK:   [[REG2:%.*]] = struct_element_addr [[REG0]], #GenWrapper._s
// CHECK:   [[REG3:%.*]] = load_borrow [[REG2]]
// CHECK:   [[REG4:%.*]] = function_ref @$s15borrow_accessor1SV1kAA5KlassCvb : $@convention(method) (@guaranteed S) -> @guaranteed Klass
// CHECK:   [[REG5:%.*]] = unchecked_ownership [[REG3]]
// CHECK:   [[REG6:%.*]] = apply [[REG4]]([[REG5]]) : $@convention(method) (@guaranteed S) -> @guaranteed Klass
// CHECK:   [[REG7:%.*]] = unchecked_ownership [[REG6]]
// CHECK:   end_borrow [[REG6]]
// CHECK:   end_borrow [[REG3]]
// CHECK:   return [[REG7]]
// CHECK: }

// CHECK-SIL: sil hidden [ossa] @$s15borrow_accessor10GenWrapperV9nested_k1AA5KlassCvb : $@convention(method) <T> (@in_guaranteed GenWrapper<T>) -> @guaranteed Klass {
// CHECK-SIL: bb0([[REG0:%.*]] : $*GenWrapper<T>):
// CHECK-SIL:   debug_value [[REG0]], let, name "self", argno 1, expr op_deref
// CHECK-SIL:   [[REG2:%.*]] = struct_element_addr [[REG0]], #GenWrapper._s
// CHECK-SIL:   [[REG3:%.*]] = load_borrow [[REG2]]
// CHECK-SIL:   [[REG4:%.*]] = function_ref @$s15borrow_accessor1SV1kAA5KlassCvb : $@convention(method) (@guaranteed S) -> @guaranteed Klass
// CHECK-SIL:   [[REG5:%.*]] = apply [[REG4]]([[REG3]]) : $@convention(method) (@guaranteed S) -> @guaranteed Klass
// CHECK-SIL:   return_borrow [[REG5]] from_scopes ([[REG5]], [[REG3]])
// CHECK-SIL: }

// CHECK: sil hidden [ossa] @$s15borrow_accessor10GenWrapperV9nested_k1AA5KlassCvz : $@convention(method) <T> (@inout GenWrapper<T>) -> @inout Klass {
// CHECK:bb0([[REG0:%.*]] : $*GenWrapper<T>):
// CHECK:  debug_value [[REG0]], var, name "self", argno 1, expr op_deref
// CHECK:  [[REG2:%.*]] = struct_element_addr [[REG0]], #GenWrapper._s
// CHECK:  [[REG3:%.*]] = function_ref @$s15borrow_accessor1SV1kAA5KlassCvz : $@convention(method) (@inout S) -> @inout Klass
// CHECK:  [[REG4:%.*]] = apply [[REG3]]([[REG2]]) : $@convention(method) (@inout S) -> @inout Klass
// CHECK:  return [[REG4]]
// CHECK: }

// CHECK: sil hidden [ossa] @$s15borrow_accessor10GenWrapperV9nested_k2AA5KlassCvb : $@convention(method) <T> (@in_guaranteed GenWrapper<T>) -> @guaranteed Klass {
// CHECK: bb0([[REG0:%.*]] : $*GenWrapper<T>):
// CHECK:   debug_value [[REG0]], let, name "self", argno 1, expr op_deref
// CHECK:   [[REG2:%.*]] = function_ref @$s15borrow_accessor10GenWrapperV1sAA1SVvb : $@convention(method) <τ_0_0> (@in_guaranteed GenWrapper<τ_0_0>) -> @guaranteed S
// CHECK:   [[REG3:%.*]] = apply [[REG2]]<T>([[REG0]]) : $@convention(method) <τ_0_0> (@in_guaranteed GenWrapper<τ_0_0>) -> @guaranteed S
// CHECK:   [[REG4:%.*]] = unchecked_ownership [[REG3]]
// CHECK:   [[REG5:%.*]] = function_ref @$s15borrow_accessor1SV1kAA5KlassCvb : $@convention(method) (@guaranteed S) -> @guaranteed Klass
// CHECK:   [[REG6:%.*]] = apply [[REG5]]([[REG4]]) : $@convention(method) (@guaranteed S) -> @guaranteed Klass
// CHECK:   [[REG7:%.*]] = unchecked_ownership [[REG6]]
// CHECK:   end_borrow [[REG6]]
// CHECK:   end_borrow [[REG3]]
// CHECK:   return [[REG7]]
// CHECK: }

// CHECK: sil hidden [ossa] @$s15borrow_accessor10GenWrapperV9nested_k2AA5KlassCvz : $@convention(method) <T> (@inout GenWrapper<T>) -> @inout Klass {
// CHECK:bb0([[REG0:%.*]] : $*GenWrapper<T>):
// CHECK:  debug_value [[REG0]], var, name "self", argno 1, expr op_deref
// CHECK:  [[REG2:%.*]] = function_ref @$s15borrow_accessor10GenWrapperV1sAA1SVvz : $@convention(method) <τ_0_0> (@inout GenWrapper<τ_0_0>) -> @inout S
// CHECK:  [[REG3:%.*]] = apply [[REG2]]<T>([[REG0]]) : $@convention(method) <τ_0_0> (@inout GenWrapper<τ_0_0>) -> @inout S
// CHECK:  [[REG4:%.*]] = function_ref @$s15borrow_accessor1SV1kAA5KlassCvz : $@convention(method) (@inout S) -> @inout Klass
// CHECK:  [[REG5:%.*]] = apply [[REG4]]([[REG3]]) : $@convention(method) (@inout S) -> @inout Klass
// CHECK:  return [[REG5]]
// CHECK: }

// CHECK: sil hidden [ossa] @$s15borrow_accessor10GenWrapperVyxSicib : $@convention(method) <T> (Int, @in_guaranteed GenWrapper<T>) -> @guaranteed_address T {
// CHECK: bb0([[REG0:%.*]] : $Int, [[REG1:%.*]] : $*GenWrapper<T>):
// CHECK:   debug_value [[REG0]], let, name "index", argno 1
// CHECK:   debug_value [[REG1]], let, name "self", argno 2, expr op_deref
// CHECK:   [[REG4:%.*]] = struct_element_addr [[REG1]], #GenWrapper._prop
// CHECK:   return [[REG4]]
// CHECK: }

// CHECK: sil hidden [ossa] @$s15borrow_accessor10GenWrapperVyxSiciz : $@convention(method) <T> (Int, @inout GenWrapper<T>) -> @inout T {
// CHECK:bb0([[REG0:%.*]] : $Int, [[REG1:%.*]] : $*GenWrapper<T>):
// CHECK:  debug_value [[REG0]], let, name "index", argno 1
// CHECK:  debug_value [[REG1]], var, name "self", argno 2, expr op_deref
// CHECK:  [[REG4:%.*]] = struct_element_addr [[REG1]], #GenWrapper._prop
// CHECK:  return [[REG4]]
// CHECK: }

// CHECK: sil hidden [ossa] @$s15borrow_accessor10GenWrapperV16nested_subscriptxvb : $@convention(method) <T> (@in_guaranteed GenWrapper<T>) -> @guaranteed_address T {
// CHECK: bb0([[REG0:%.*]] : $*GenWrapper<T>):
// CHECK:   debug_value [[REG0]], let, name "self", argno 1, expr op_deref
// CHECK:   [[REG2:%.*]] = integer_literal $Builtin.IntLiteral, 0
// CHECK:   [[REG3:%.*]] = metatype $@thin Int.Type
// CHECK:   [[REG4:%.*]] = function_ref @$sSi22_builtinIntegerLiteralSiBI_tcfC : $@convention(method) (Builtin.IntLiteral, @thin Int.Type) -> Int
// CHECK:   [[REG5:%.*]] = apply [[REG4]]([[REG2]], [[REG3]]) : $@convention(method) (Builtin.IntLiteral, @thin Int.Type) -> Int
// CHECK:   [[REG6:%.*]] = function_ref @$s15borrow_accessor10GenWrapperVyxSicib : $@convention(method) <τ_0_0> (Int, @in_guaranteed GenWrapper<τ_0_0>) -> @guaranteed_address τ_0_0
// CHECK:   [[REG7:%.*]] = apply [[REG6]]<T>([[REG5]], [[REG0]]) : $@convention(method) <τ_0_0> (Int, @in_guaranteed GenWrapper<τ_0_0>) -> @guaranteed_address τ_0_0
// CHECK:   return [[REG7]]
// CHECK: }

// CHECK: sil hidden [ossa] @$s15borrow_accessor10GenWrapperV16nested_subscriptxvz : $@convention(method) <T> (@inout GenWrapper<T>) -> @inout T {
// CHECK:bb0([[REG0:%.*]] : $*GenWrapper<T>):
// CHECK:  debug_value [[REG0]], var, name "self", argno 1, expr op_deref
// CHECK:  [[REG2:%.*]] = integer_literal $Builtin.IntLiteral, 0
// CHECK:  [[REG3:%.*]] = metatype $@thin Int.Type
// CHECK:  [[REG4:%.*]] = function_ref @$sSi22_builtinIntegerLiteralSiBI_tcfC : $@convention(method) (Builtin.IntLiteral, @thin Int.Type) -> Int
// CHECK:  [[REG5:%.*]] = apply [[REG4]]([[REG2]], [[REG3]]) : $@convention(method) (Builtin.IntLiteral, @thin Int.Type) -> Int
// CHECK:  [[REG6:%.*]] = function_ref @$s15borrow_accessor10GenWrapperVyxSiciz : $@convention(method) <τ_0_0> (Int, @inout GenWrapper<τ_0_0>) -> @inout τ_0_0
// CHECK:  [[REG7:%.*]] = apply [[REG6]]<T>([[REG5]], [[REG0]]) : $@convention(method) <τ_0_0> (Int, @inout GenWrapper<τ_0_0>) -> @inout τ_0_0
// CHECK:  return [[REG7]]
// CHECK: }

// CHECK: sil [ossa] @$s15borrow_accessor12GenNCWrapperVAARi_zrlE4propxvb : $@convention(method) <T where T : ~Copyable> (@in_guaranteed GenNCWrapper<T>) -> @guaranteed_address T {
// CHECK: bb0([[REG0:%.*]] : $*GenNCWrapper<T>):
// CHECK:   debug_value [[REG0]], let, name "self", argno 1, expr op_deref
// CHECK:   [[REG2:%.*]] = mark_unresolved_non_copyable_value [no_consume_or_assign] [[REG0]]
// CHECK:   [[REG3:%.*]] = struct_element_addr [[REG2]], #GenNCWrapper._prop
// CHECK:   return [[REG3]]
// CHECK: }

// CHECK: sil [ossa] @$s15borrow_accessor12GenNCWrapperVAARi_zrlE4propxvz : $@convention(method) <T where T : ~Copyable> (@inout GenNCWrapper<T>) -> @inout T {
// CHECK:bb0([[REG0:%.*]] : $*GenNCWrapper<T>):
// CHECK:  debug_value [[REG0]], var, name "self", argno 1, expr op_deref
// CHECK:  [[REG2:%.*]] = mark_unresolved_non_copyable_value [consumable_and_assignable] [[REG0]]
// CHECK:  [[REG3:%.*]] = struct_element_addr [[REG2]], #GenNCWrapper._prop
// CHECK:  return [[REG3]]
// CHECK: }

// CHECK: sil hidden [ossa] @$s15borrow_accessor12GenNCWrapperVAARi_zrlE2ncAA2NCVvb : $@convention(method) <T where T : ~Copyable> (@in_guaranteed GenNCWrapper<T>) -> @guaranteed NC {
// CHECK: bb0([[REG0:%.*]] : $*GenNCWrapper<T>):
// CHECK:   debug_value [[REG0]], let, name "self", argno 1, expr op_deref
// CHECK:   [[REG2:%.*]] = mark_unresolved_non_copyable_value [no_consume_or_assign] [[REG0]]
// CHECK:   [[REG3:%.*]] = struct_element_addr [[REG2]], #GenNCWrapper._nc
// CHECK:   [[REG4:%.*]] = load_borrow [[REG3]]
// CHECK:   [[REG5:%.*]] = unchecked_ownership [[REG4]]
// CHECK:   end_borrow [[REG4]]
// CHECK:   return [[REG5]]
// CHECK: }

// CHECK-SIL: sil hidden [ossa] @$s15borrow_accessor12GenNCWrapperVAARi_zrlE2ncAA2NCVvb : $@convention(method) <T where T : ~Copyable> (@in_guaranteed GenNCWrapper<T>) -> @guaranteed NC {
// CHECK-SIL: bb0([[REG0:%.*]] : $*GenNCWrapper<T>):
// CHECK-SIL:   debug_value [[REG0]], let, name "self", argno 1, expr op_deref
// CHECK-SIL:   [[REG2:%.*]] = mark_unresolved_non_copyable_value [no_consume_or_assign] [[REG0]]
// CHECK-SIL:   [[REG3:%.*]] = struct_element_addr [[REG2]], #GenNCWrapper._nc
// CHECK-SIL:   [[REG4:%.*]] = load_borrow [[REG3]]
// CHECK-SIL:   return_borrow [[REG4]] from_scopes ([[REG4]])
// CHECK-SIL: }

// CHECK: sil hidden [ossa] @$s15borrow_accessor12GenNCWrapperVAARi_zrlE2ncAA2NCVvz : $@convention(method) <T where T : ~Copyable> (@inout GenNCWrapper<T>) -> @inout NC {
// CHECK:bb0([[REG0:%.*]] : $*GenNCWrapper<T>):
// CHECK:  debug_value [[REG0]], var, name "self", argno 1, expr op_deref
// CHECK:  [[REG2:%.*]] = mark_unresolved_non_copyable_value [consumable_and_assignable] [[REG0]]
// CHECK:  [[REG3:%.*]] = struct_element_addr [[REG2]], #GenNCWrapper._nc
// CHECK:  return [[REG3]]
// CHECK: }

// CHECK: sil hidden [ossa] @$s15borrow_accessor12GenNCWrapperVAARi_zrlE3ncwAA0D0Vvb : $@convention(method) <T where T : ~Copyable> (@in_guaranteed GenNCWrapper<T>) -> @guaranteed NCWrapper {
// CHECK: bb0([[REG0:%.*]] : $*GenNCWrapper<T>):
// CHECK:   debug_value [[REG0]], let, name "self", argno 1, expr op_deref
// CHECK:   [[REG2:%.*]] = mark_unresolved_non_copyable_value [no_consume_or_assign] [[REG0]]
// CHECK:   [[REG3:%.*]] = struct_element_addr [[REG2]], #GenNCWrapper._ncw
// CHECK:   [[REG4:%.*]] = load_borrow [[REG3]]
// CHECK:   [[REG5:%.*]] = unchecked_ownership [[REG4]]
// CHECK:   end_borrow [[REG4]]
// CHECK:   return [[REG5]]
// CHECK: }

// CHECK-SIL: sil hidden [ossa] @$s15borrow_accessor12GenNCWrapperVAARi_zrlE3ncwAA0D0Vvb : $@convention(method) <T where T : ~Copyable> (@in_guaranteed GenNCWrapper<T>) -> @guaranteed NCWrapper {
// CHECK-SIL: bb0([[REG0:%.*]] : $*GenNCWrapper<T>):
// CHECK-SIL:   debug_value [[REG0]], let, name "self", argno 1, expr op_deref
// CHECK-SIL:   [[REG2:%.*]] = mark_unresolved_non_copyable_value [no_consume_or_assign] [[REG0]]
// CHECK-SIL:   [[REG3:%.*]] = struct_element_addr [[REG2]], #GenNCWrapper._ncw
// CHECK-SIL:   [[REG4:%.*]] = load_borrow [[REG3]]
// CHECK-SIL:   return_borrow [[REG4]] from_scopes ([[REG4]])
// CHECK-SIL: }

// CHECK: sil hidden [ossa] @$s15borrow_accessor12GenNCWrapperVAARi_zrlE3ncwAA0D0Vvz : $@convention(method) <T where T : ~Copyable> (@inout GenNCWrapper<T>) -> @inout NCWrapper {
// CHECK:bb0([[REG0:%.*]] : $*GenNCWrapper<T>):
// CHECK:  debug_value [[REG0]], var, name "self", argno 1, expr op_deref
// CHECK:  [[REG2:%.*]] = mark_unresolved_non_copyable_value [consumable_and_assignable] [[REG0]]
// CHECK:  [[REG3:%.*]] = struct_element_addr [[REG2]], #GenNCWrapper._ncw
// CHECK:  return [[REG3]]
// CHECK: }

// CHECK: sil hidden [ossa] @$s15borrow_accessor12GenNCWrapperVAARi_zrlE12nested_prop1xvb : $@convention(method) <T where T : ~Copyable> (@in_guaranteed GenNCWrapper<T>) -> @guaranteed_address T {
// CHECK: bb0([[REG0:%.*]] : $*GenNCWrapper<T>):
// CHECK:   debug_value [[REG0]], let, name "self", argno 1, expr op_deref
// CHECK:   [[REG2:%.*]] = mark_unresolved_non_copyable_value [no_consume_or_assign] [[REG0]]
// CHECK:   [[REG3:%.*]] = struct_element_addr [[REG2]], #GenNCWrapper._w
// CHECK:   [[REG4:%.*]] = function_ref @$s15borrow_accessor15SimpleNCWrapperVAARi_zrlE4propxvb : $@convention(method) <τ_0_0 where τ_0_0 : ~Copyable> (@in_guaranteed SimpleNCWrapper<τ_0_0>) -> @guaranteed_address τ_0_0
// CHECK:   [[REG5:%.*]] = apply [[REG4]]<T>([[REG3]]) : $@convention(method) <τ_0_0 where τ_0_0 : ~Copyable> (@in_guaranteed SimpleNCWrapper<τ_0_0>) -> @guaranteed_address τ_0_0
// CHECK:   [[REG6:%.*]] = mark_unresolved_non_copyable_value [no_consume_or_assign] [[REG5]]
// CHECK:   return [[REG6]]
// CHECK: }

// CHECK: sil hidden [ossa] @$s15borrow_accessor12GenNCWrapperVAARi_zrlE12nested_prop1xvz : $@convention(method) <T where T : ~Copyable> (@inout GenNCWrapper<T>) -> @inout T {
// CHECK:bb0([[REG0:%.*]] : $*GenNCWrapper<T>):
// CHECK:  debug_value [[REG0]], var, name "self", argno 1, expr op_deref
// CHECK:  [[REG2:%.*]] = mark_unresolved_non_copyable_value [consumable_and_assignable] [[REG0]]
// CHECK:  [[REG3:%.*]] = struct_element_addr [[REG2]], #GenNCWrapper._w
// CHECK:  [[REG4:%.*]] = function_ref @$s15borrow_accessor15SimpleNCWrapperVAARi_zrlE4propxvz : $@convention(method) <τ_0_0 where τ_0_0 : ~Copyable> (@inout SimpleNCWrapper<τ_0_0>) -> @inout τ_0_0
// CHECK:  [[REG5:%.*]] = apply [[REG4]]<T>([[REG3]]) : $@convention(method) <τ_0_0 where τ_0_0 : ~Copyable> (@inout SimpleNCWrapper<τ_0_0>) -> @inout τ_0_0
// CHECK:  [[REG6:%.*]] = mark_unresolved_non_copyable_value [assignable_but_not_consumable] [[REG5]]
// CHECK:  return [[REG6]]
// CHECK: }

// CHECK: sil hidden [ossa] @$s15borrow_accessor12GenNCWrapperVAARi_zrlE12nested_prop2xvb : $@convention(method) <T where T : ~Copyable> (@in_guaranteed GenNCWrapper<T>) -> @guaranteed_address T {
// CHECK:bb0([[REG0:%.*]] : $*GenNCWrapper<T>):
// CHECK:  debug_value [[REG0]], let, name "self", argno 1, expr op_deref
// CHECK:  [[REG2:%.*]] = mark_unresolved_non_copyable_value [no_consume_or_assign] [[REG0]]
// CHECK:  [[REG3:%.*]] = function_ref @$s15borrow_accessor12GenNCWrapperVAARi_zrlE4propxvb : $@convention(method) <τ_0_0 where τ_0_0 : ~Copyable> (@in_guaranteed GenNCWrapper<τ_0_0>) -> @guaranteed_address τ_0_0
// CHECK:  [[REG4:%.*]] = apply [[REG3]]<T>([[REG2]]) : $@convention(method) <τ_0_0 where τ_0_0 : ~Copyable> (@in_guaranteed GenNCWrapper<τ_0_0>) -> @guaranteed_address τ_0_0
// CHECK:  [[REG5:%.*]] = mark_unresolved_non_copyable_value [no_consume_or_assign] [[REG4]]
// CHECK:  return [[REG5]]
// CHECK: }

// CHECK: sil hidden [ossa] @$s15borrow_accessor12GenNCWrapperVAARi_zrlE12nested_prop2xvz : $@convention(method) <T where T : ~Copyable> (@inout GenNCWrapper<T>) -> @inout T {
// CHECK:bb0([[REG0:%.*]] : $*GenNCWrapper<T>):
// CHECK:  debug_value [[REG0]], var, name "self", argno 1, expr op_deref
// CHECK:  [[REG2:%.*]] = mark_unresolved_non_copyable_value [consumable_and_assignable] [[REG0]]
// CHECK:  [[REG3:%.*]] = function_ref @$s15borrow_accessor12GenNCWrapperVAARi_zrlE4propxvz : $@convention(method) <τ_0_0 where τ_0_0 : ~Copyable> (@inout GenNCWrapper<τ_0_0>) -> @inout τ_0_0
// CHECK:  [[REG4:%.*]] = apply [[REG3]]<T>([[REG2]]) : $@convention(method) <τ_0_0 where τ_0_0 : ~Copyable> (@inout GenNCWrapper<τ_0_0>) -> @inout τ_0_0
// CHECK:  [[REG5:%.*]] = mark_unresolved_non_copyable_value [assignable_but_not_consumable] [[REG4]]
// CHECK:  return [[REG5]]
// CHECK: }

// CHECK: sil hidden [ossa] @$s15borrow_accessor12GenNCWrapperVAARi_zrlE10nested_nc1AA2NCVvb : $@convention(method) <T where T : ~Copyable> (@in_guaranteed GenNCWrapper<T>) -> @guaranteed NC {
// CHECK: bb0([[REG0:%.*]] : $*GenNCWrapper<T>):
// CHECK:   debug_value [[REG0]], let, name "self", argno 1, expr op_deref
// CHECK:   [[REG2:%.*]] = mark_unresolved_non_copyable_value [no_consume_or_assign] [[REG0]]
// CHECK:   [[REG3:%.*]] = struct_element_addr [[REG2]], #GenNCWrapper._ncw
// CHECK:   [[REG4:%.*]] = load_borrow [[REG3]]
// CHECK:   [[REG5:%.*]] = function_ref @$s15borrow_accessor9NCWrapperV2ncAA2NCVvb : $@convention(method) (@guaranteed NCWrapper) -> @guaranteed NC
// CHECK:   [[REG6:%.*]] = unchecked_ownership [[REG4]]
// CHECK:   [[REG7:%.*]] = apply [[REG5]]([[REG6]]) : $@convention(method) (@guaranteed NCWrapper) -> @guaranteed NC
// CHECK:   [[REG8:%.*]] = unchecked_ownership [[REG7]]
// CHECK:   [[REG9:%.*]] = copy_value [[REG8]]
// CHECK:   [[REG10:%.*]] = mark_unresolved_non_copyable_value [no_consume_or_assign] [[REG9]]
// CHECK:   [[REG11:%.*]] = begin_borrow [[REG10]]
// CHECK:   end_borrow [[REG7]]
// CHECK:   end_borrow [[REG4]]
// CHECK:   end_borrow [[REG11]]
// CHECK:   destroy_value [[REG10]]
// CHECK:   return [[REG8]]
// CHECK: }

// CHECK-SIL: sil hidden [ossa] @$s15borrow_accessor12GenNCWrapperVAARi_zrlE10nested_nc1AA2NCVvb : $@convention(method) <T where T : ~Copyable> (@in_guaranteed GenNCWrapper<T>) -> @guaranteed NC {
// CHECK-SIL: bb0([[REG0:%.*]] : $*GenNCWrapper<T>):
// CHECK-SIL:   debug_value [[REG0]], let, name "self", argno 1, expr op_deref
// CHECK-SIL:   [[REG2:%.*]] = mark_unresolved_non_copyable_value [no_consume_or_assign] [[REG0]]
// CHECK-SIL:   [[REG3:%.*]] = struct_element_addr [[REG2]], #GenNCWrapper._ncw
// CHECK-SIL:   [[REG4:%.*]] = load_borrow [[REG3]]
// CHECK-SIL:   [[REG5:%.*]] = function_ref @$s15borrow_accessor9NCWrapperV2ncAA2NCVvb : $@convention(method) (@guaranteed NCWrapper) -> @guaranteed NC
// CHECK-SIL:   [[REG6:%.*]] = apply [[REG5]]([[REG4]]) : $@convention(method) (@guaranteed NCWrapper) -> @guaranteed NC
// CHECK-SIL:   [[REG7:%.*]] = copy_value [[REG6]]
// CHECK-SIL:   [[REG8:%.*]] = mark_unresolved_non_copyable_value [no_consume_or_assign] [[REG7]]
// CHECK-SIL:   destroy_value [[REG8]]
// CHECK-SIL:   return_borrow [[REG6]] from_scopes ([[REG6]], [[REG4]])
// CHECK-SIL: }

// CHECK: sil hidden [ossa] @$s15borrow_accessor12GenNCWrapperVAARi_zrlE10nested_nc1AA2NCVvz : $@convention(method) <T where T : ~Copyable> (@inout GenNCWrapper<T>) -> @inout NC {
// CHECK:bb0([[REG0:%.*]] : $*GenNCWrapper<T>):
// CHECK:  debug_value [[REG0]], var, name "self", argno 1, expr op_deref
// CHECK:  [[REG2:%.*]] = mark_unresolved_non_copyable_value [consumable_and_assignable] [[REG0]]
// CHECK:  [[REG3:%.*]] = struct_element_addr [[REG2]], #GenNCWrapper._ncw
// CHECK:  [[REG4:%.*]] = function_ref @$s15borrow_accessor9NCWrapperV2ncAA2NCVvz : $@convention(method) (@inout NCWrapper) -> @inout NC
// CHECK:  [[REG5:%.*]] = apply [[REG4]]([[REG3]]) : $@convention(method) (@inout NCWrapper) -> @inout NC
// CHECK:  [[REG6:%.*]] = mark_unresolved_non_copyable_value [assignable_but_not_consumable] [[REG5]]
// CHECK:  return [[REG6]]
// CHECK: }

// CHECK: sil hidden [ossa] @$s15borrow_accessor12GenNCWrapperVAARi_zrlE10nested_nc2AA2NCVvb : $@convention(method) <T where T : ~Copyable> (@in_guaranteed GenNCWrapper<T>) -> @guaranteed NC {
// CHECK: bb0([[REG0:%.*]] : $*GenNCWrapper<T>):
// CHECK:   debug_value [[REG0]], let, name "self", argno 1, expr op_deref
// CHECK:   [[REG2:%.*]] = mark_unresolved_non_copyable_value [no_consume_or_assign] [[REG0]]
// CHECK:   [[REG3:%.*]] = function_ref @$s15borrow_accessor12GenNCWrapperVAARi_zrlE3ncwAA0D0Vvb : $@convention(method) <τ_0_0 where τ_0_0 : ~Copyable> (@in_guaranteed GenNCWrapper<τ_0_0>) -> @guaranteed NCWrapper
// CHECK:   [[REG4:%.*]] = apply [[REG3]]<T>([[REG2]]) : $@convention(method) <τ_0_0 where τ_0_0 : ~Copyable> (@in_guaranteed GenNCWrapper<τ_0_0>) -> @guaranteed NCWrapper
// CHECK:   [[REG5:%.*]] = unchecked_ownership [[REG4]]
// CHECK:   [[REG6:%.*]] = copy_value [[REG5]]
// CHECK:   [[REG7:%.*]] = mark_unresolved_non_copyable_value [no_consume_or_assign] [[REG6]]
// CHECK:   [[REG8:%.*]] = begin_borrow [[REG7]]
// CHECK:   [[REG9:%.*]] = function_ref @$s15borrow_accessor9NCWrapperV2ncAA2NCVvb : $@convention(method) (@guaranteed NCWrapper) -> @guaranteed NC
// CHECK:   [[REG10:%.*]] = apply [[REG9]]([[REG5]]) : $@convention(method) (@guaranteed NCWrapper) -> @guaranteed NC
// CHECK:   [[REG11:%.*]] = unchecked_ownership [[REG10]]
// CHECK:   [[REG12:%.*]] = copy_value [[REG11]]
// CHECK:   [[REG13:%.*]] = mark_unresolved_non_copyable_value [no_consume_or_assign] [[REG12]]
// CHECK:   [[REG14:%.*]] = begin_borrow [[REG13]]
// CHECK:   end_borrow [[REG10]]
// CHECK:   end_borrow [[REG4]]
// CHECK:   end_borrow [[REG14]]
// CHECK:   destroy_value [[REG13]]
// CHECK:   end_borrow [[REG8]]
// CHECK:   destroy_value [[REG7]]
// CHECK:   return [[REG11]]
// CHECK: }

// CHECK: sil hidden [ossa] @$s15borrow_accessor12GenNCWrapperVAARi_zrlE10nested_nc2AA2NCVvz : $@convention(method) <T where T : ~Copyable> (@inout GenNCWrapper<T>) -> @inout NC {
// CHECK:bb0([[REG0:%.*]] : $*GenNCWrapper<T>):
// CHECK:  debug_value [[REG0]], var, name "self", argno 1, expr op_deref
// CHECK:  [[REG2:%.*]] = mark_unresolved_non_copyable_value [consumable_and_assignable] [[REG0]]
// CHECK:  [[REG3:%.*]] = function_ref @$s15borrow_accessor12GenNCWrapperVAARi_zrlE3ncwAA0D0Vvz : $@convention(method) <τ_0_0 where τ_0_0 : ~Copyable> (@inout GenNCWrapper<τ_0_0>) -> @inout NCWrapper
// CHECK:  [[REG4:%.*]] = apply [[REG3]]<T>([[REG2]]) : $@convention(method) <τ_0_0 where τ_0_0 : ~Copyable> (@inout GenNCWrapper<τ_0_0>) -> @inout NCWrapper
// CHECK:  [[REG5:%.*]] = mark_unresolved_non_copyable_value [assignable_but_not_consumable] [[REG4]]
// CHECK:  [[REG6:%.*]] = function_ref @$s15borrow_accessor9NCWrapperV2ncAA2NCVvz : $@convention(method) (@inout NCWrapper) -> @inout NC
// CHECK:  [[REG7:%.*]] = apply [[REG6]]([[REG5]]) : $@convention(method) (@inout NCWrapper) -> @inout NC
// CHECK:  [[REG8:%.*]] = mark_unresolved_non_copyable_value [assignable_but_not_consumable] [[REG7]]
// CHECK:  return [[REG8]]
// CHECK: }

// CHECK: sil hidden [ossa] @$s15borrow_accessor12GenNCWrapperVAARi_zrlEyxSicib : $@convention(method) <T where T : ~Copyable> (Int, @in_guaranteed GenNCWrapper<T>) -> @guaranteed_address T {
// CHECK: bb0([[REG0:%.*]] : $Int, [[REG1:%.*]] : $*GenNCWrapper<T>):
// CHECK:   debug_value [[REG0]], let, name "index", argno 1
// CHECK:   debug_value [[REG1]], let, name "self", argno 2, expr op_deref
// CHECK:   [[REG4:%.*]] = mark_unresolved_non_copyable_value [no_consume_or_assign] [[REG1]]
// CHECK:   [[REG5:%.*]] = struct_element_addr [[REG4]], #GenNCWrapper._prop
// CHECK:   return [[REG5]]
// CHECK: }

// CHECK: sil hidden [ossa] @$s15borrow_accessor12GenNCWrapperVAARi_zrlEyxSiciz : $@convention(method) <T where T : ~Copyable> (Int, @inout GenNCWrapper<T>) -> @inout T {
// CHECK:bb0([[REG0:%.*]] : $Int, [[REG1:%.*]] : $*GenNCWrapper<T>):
// CHECK:  debug_value [[REG0]], let, name "index", argno 1
// CHECK:  debug_value [[REG1]], var, name "self", argno 2, expr op_deref
// CHECK:  [[REG4:%.*]] = mark_unresolved_non_copyable_value [consumable_and_assignable] [[REG1]]
// CHECK:  [[REG5:%.*]] = struct_element_addr [[REG4]], #GenNCWrapper._prop
// CHECK:  return [[REG5]]
// CHECK: }

// CHECK: sil hidden [ossa] @$s15borrow_accessor12GenNCWrapperVAARi_zrlE16nested_subscriptxvb : $@convention(method) <T where T : ~Copyable> (@in_guaranteed GenNCWrapper<T>) -> @guaranteed_address T {
// CHECK: bb0([[REG0:%.*]] : $*GenNCWrapper<T>):
// CHECK:   debug_value [[REG0]], let, name "self", argno 1, expr op_deref
// CHECK:   [[REG2:%.*]] = mark_unresolved_non_copyable_value [no_consume_or_assign] [[REG0]]
// CHECK:   [[REG3:%.*]] = integer_literal $Builtin.IntLiteral, 0
// CHECK:   [[REG4:%.*]] = metatype $@thin Int.Type
// CHECK:   [[REG5:%.*]] = function_ref @$sSi22_builtinIntegerLiteralSiBI_tcfC : $@convention(method) (Builtin.IntLiteral, @thin Int.Type) -> Int
// CHECK:   [[REG6:%.*]] = apply [[REG5]]([[REG3]], [[REG4]]) : $@convention(method) (Builtin.IntLiteral, @thin Int.Type) -> Int
// CHECK:   [[REG7:%.*]] = function_ref @$s15borrow_accessor12GenNCWrapperVAARi_zrlEyxSicib : $@convention(method) <τ_0_0 where τ_0_0 : ~Copyable> (Int, @in_guaranteed GenNCWrapper<τ_0_0>) -> @guaranteed_address τ_0_0
// CHECK:   [[REG8:%.*]] = apply [[REG7]]<T>([[REG6]], [[REG2]]) : $@convention(method) <τ_0_0 where τ_0_0 : ~Copyable> (Int, @in_guaranteed GenNCWrapper<τ_0_0>) -> @guaranteed_address τ_0_0
// CHECK:   [[REG9:%.*]] = mark_unresolved_non_copyable_value [no_consume_or_assign] [[REG8]]
// CHECK:   return [[REG9]]
// CHECK: }

// CHECK: sil hidden [ossa] @$s15borrow_accessor12GenNCWrapperVAARi_zrlE16nested_subscriptxvz : $@convention(method) <T where T : ~Copyable> (@inout GenNCWrapper<T>) -> @inout T {
// CHECK:bb0([[REG0:%.*]] : $*GenNCWrapper<T>):
// CHECK:  debug_value [[REG0]], var, name "self", argno 1, expr op_deref
// CHECK:  [[REG2:%.*]] = mark_unresolved_non_copyable_value [consumable_and_assignable] [[REG0]]
// CHECK:  [[REG3:%.*]] = integer_literal $Builtin.IntLiteral, 0
// CHECK:  [[REG4:%.*]] = metatype $@thin Int.Type
// CHECK:  [[REG5:%.*]] = function_ref @$sSi22_builtinIntegerLiteralSiBI_tcfC : $@convention(method) (Builtin.IntLiteral, @thin Int.Type) -> Int
// CHECK:  [[REG6:%.*]] = apply [[REG5]]([[REG3]], [[REG4]]) : $@convention(method) (Builtin.IntLiteral, @thin Int.Type) -> Int
// CHECK:  [[REG7:%.*]] = function_ref @$s15borrow_accessor12GenNCWrapperVAARi_zrlEyxSiciz : $@convention(method) <τ_0_0 where τ_0_0 : ~Copyable> (Int, @inout GenNCWrapper<τ_0_0>) -> @inout τ_0_0
// CHECK:  [[REG8:%.*]] = apply [[REG7]]<T>([[REG6]], [[REG2]]) : $@convention(method) <τ_0_0 where τ_0_0 : ~Copyable> (Int, @inout GenNCWrapper<τ_0_0>) -> @inout τ_0_0
// CHECK:  [[REG9:%.*]] = mark_unresolved_non_copyable_value [assignable_but_not_consumable] [[REG8]]
// CHECK:  return [[REG9]]
// CHECK: }

public struct SafeContainer<Element: ~Copyable >: ~Copyable {
  var _storage: UnsafeMutableBufferPointer<Element>
  var _count: Int

  public subscript(index: Int) -> Element {
    @_unsafeSelfDependentResult
    borrow {
      precondition(index >= 0 && index < _count, "Index out of bounds")
      return _storage.baseAddress.unsafelyUnwrapped.advanced(by: index).pointee
    }
    @_unsafeSelfDependentResult
    nonmutating mutate {
      precondition(index >= 0 && index < _count, "Index out of bounds")
      return &_storage.baseAddress.unsafelyUnwrapped.advanced(by: index).pointee
    }
  }
}

public enum E<T> {
  case none
  case some(T)

  var global_int_prop: Int {
    borrow {
      return global_int
    }
  }

  var global_k1: Klass {
    borrow {
      return global_klass
    }
  }

  var global_k2: Klass {
    borrow {
      return global_wrapper._k
    }
  }

  var global_k3: Klass {
    borrow {
      return global_wrapper.k
    }
  }

  var global_k4: AnyObject {
    borrow {
      return global_generic
    }
  }
}

class KlassBorrowLet {
  let _k: Klass

  init(_ k: Klass) {
    self._k = k
  }

  var k: Klass {
    borrow {
      return _k
    }
  }
}

class KlassBorrowGlobalLet {
  var k: Klass {
    borrow {
      return global_klass
    }
  }
}

class KlassBorrowMutateUMBP<Element> {
  let _storage: UnsafeMutableBufferPointer<Element>

  init(_ storage: UnsafeMutableBufferPointer<Element>) {
    self._storage = storage
  }

  var first: Element {
    @_unsafeSelfDependentResult
    borrow {
      return unsafe _storage.baseAddress.unsafelyUnwrapped.pointee
    }
    @_unsafeSelfDependentResult
    mutate {
      return unsafe &_storage.baseAddress.unsafelyUnwrapped.pointee
    }
  }
}

// CHECK: sil hidden [ossa] @$s15borrow_accessor14KlassBorrowLetC1kAA0C0Cvb : $@convention(method) (@guaranteed KlassBorrowLet) -> @guaranteed Klass {
// CHECK: bb0([[REG0:%.*]] : @guaranteed $KlassBorrowLet):
// CHECK:   [[REG2:%.*]] = ref_element_addr [[REG0]], #KlassBorrowLet._k
// CHECK:   [[REG3:%.*]] = load_borrow [[REG2]]
// CHECK:   [[REG4:%.*]] = unchecked_ownership [[REG3]]
// CHECK:   end_borrow [[REG3]]
// CHECK:   return [[REG4]]
// CHECK: }

// CHECK: sil hidden [ossa] @$s15borrow_accessor20KlassBorrowGlobalLetC1kAA0C0Cvb : $@convention(method) (@guaranteed KlassBorrowGlobalLet) -> @guaranteed Klass {
// CHECK: bb0([[REG0:%.*]] : @guaranteed $KlassBorrowGlobalLet):
// CHECK:   [[REG1:%.*]] = global_addr @$s15borrow_accessor12global_klassAA5KlassCvp : $*Klass
// CHECK:   [[REG3:%.*]] = load_borrow [[REG1]]
// CHECK:   [[REG4:%.*]] = unchecked_ownership [[REG3]]
// CHECK:   end_borrow [[REG3]]
// CHECK:   return [[REG4]]
// CHECK: }

// CHECK: sil hidden [ossa] @$s15borrow_accessor21KlassBorrowMutateUMBPC5firstxvb : $@convention(method) <Element> (@guaranteed KlassBorrowMutateUMBP<Element>) -> @guaranteed_address Element {
// CHECK: bb0([[REG0:%.*]] : @guaranteed $KlassBorrowMutateUMBP<Element>):
// CHECK:   [[REG2:%.*]] = ref_element_addr [[REG0]], #KlassBorrowMutateUMBP._storage
// CHECK:   [[REG3:%.*]] = alloc_stack $Optional<UnsafeMutablePointer<Element>>
// CHECK:   [[REG4:%.*]] = load [trivial] [[REG2]]
// CHECK:   [[REG5:%.*]] = function_ref @$sSr11baseAddressSpyxGSgvg : $@convention(method) <τ_0_0 where τ_0_0 : ~Copyable> (UnsafeMutableBufferPointer<τ_0_0>) -> Optional<UnsafeMutablePointer<τ_0_0>>
// CHECK:   [[REG6:%.*]] = apply [[REG5]]<Element>([[REG4]]) : $@convention(method) <τ_0_0 where τ_0_0 : ~Copyable> (UnsafeMutableBufferPointer<τ_0_0>) -> Optional<UnsafeMutablePointer<τ_0_0>>
// CHECK:   store [[REG6]] to [trivial] [[REG3]]
// CHECK:   [[LOADED_OPT:%.*]] = load [trivial] [[REG3]]
// CHECK:   [[REG8:%.*]] = alloc_stack $UnsafeMutablePointer<Element>
// CHECK:   [[IN_OPT:%.*]] = alloc_stack $Optional<UnsafeMutablePointer<Element>>
// CHECK:   store [[LOADED_OPT]] to [trivial] [[IN_OPT]]
// CHECK:   [[REG9:%.*]] = function_ref @$sSq17unsafelyUnwrappedxvg : $@convention(method) <τ_0_0 where τ_0_0 : ~Copyable, τ_0_0 : ~Escapable> (@in Optional<τ_0_0>) -> @lifetime(copy 0) @out τ_0_0
// CHECK:   [[REG10:%.*]] = apply [[REG9]]<UnsafeMutablePointer<Element>>([[REG8]], [[IN_OPT]]) : $@convention(method) <τ_0_0 where τ_0_0 : ~Copyable, τ_0_0 : ~Escapable> (@in Optional<τ_0_0>) -> @lifetime(copy 0) @out τ_0_0
// CHECK:   [[REG11:%.*]] = load [trivial] [[REG8]]
// CHECK:   [[REG12:%.*]] = function_ref @$sSpsRi_zrlE7pointeexvlu : $@convention(method) <τ_0_0 where τ_0_0 : ~Copyable> (UnsafeMutablePointer<τ_0_0>) -> UnsafePointer<τ_0_0>
// CHECK:   [[REG13:%.*]] = apply [[REG12]]<Element>([[REG11]]) : $@convention(method) <τ_0_0 where τ_0_0 : ~Copyable> (UnsafeMutablePointer<τ_0_0>) -> UnsafePointer<τ_0_0>
// CHECK:   [[REG14:%.*]] = struct_extract [[REG13]], #UnsafePointer._rawValue
// CHECK:   [[REG15:%.*]] = pointer_to_address [[REG14]] to [strict] $*Element
// CHECK:   [[REG16:%.*]] = mark_dependence [unresolved] [[REG15]] on [[REG11]]
// CHECK:   [[REG17:%.*]] = begin_access [read] [unsafe] [[REG16]]
// CHECK:   end_access [[REG17]]
// CHECK:   dealloc_stack [[REG8]]
// CHECK:   dealloc_stack [[REG3]]
// CHECK:   return [[REG17]]
// CHECK: }

// CHECK: sil hidden [ossa] @$s15borrow_accessor21KlassBorrowMutateUMBPC5firstxvz : $@convention(method) <Element> (@guaranteed KlassBorrowMutateUMBP<Element>) -> @inout Element {
// CHECK: bb0([[REG0:%.*]] : @guaranteed $KlassBorrowMutateUMBP<Element>):
// CHECK:   [[REG2:%.*]] = ref_element_addr [[REG0]], #KlassBorrowMutateUMBP._storage
// CHECK:   [[REG3:%.*]] = alloc_stack $Optional<UnsafeMutablePointer<Element>>
// CHECK:   [[REG4:%.*]] = load [trivial] [[REG2]]
// CHECK:   [[REG5:%.*]] = function_ref @$sSr11baseAddressSpyxGSgvg : $@convention(method) <τ_0_0 where τ_0_0 : ~Copyable> (UnsafeMutableBufferPointer<τ_0_0>) -> Optional<UnsafeMutablePointer<τ_0_0>>
// CHECK:   [[REG6:%.*]] = apply [[REG5]]<Element>([[REG4]]) : $@convention(method) <τ_0_0 where τ_0_0 : ~Copyable> (UnsafeMutableBufferPointer<τ_0_0>) -> Optional<UnsafeMutablePointer<τ_0_0>>
// CHECK:   store [[REG6]] to [trivial] [[REG3]]
// CHECK:   [[REG8:%.*]] = alloc_stack $UnsafeMutablePointer<Element>
// CHECK:   [[LOADED_OPT:%.*]] = load [trivial] [[REG3]]
// CHECK:   [[IN_OPT:%.*]] = alloc_stack $Optional<UnsafeMutablePointer<Element>>
// CHECK:   store [[LOADED_OPT]] to [trivial] [[IN_OPT]]
// CHECK:   [[REG9:%.*]] = function_ref @$sSq17unsafelyUnwrappedxvg : $@convention(method) <τ_0_0 where τ_0_0 : ~Copyable, τ_0_0 : ~Escapable> (@in Optional<τ_0_0>) -> @lifetime(copy 0) @out τ_0_0
// CHECK:   [[REG10:%.*]] = apply [[REG9]]<UnsafeMutablePointer<Element>>([[REG8]], [[IN_OPT]]) : $@convention(method) <τ_0_0 where τ_0_0 : ~Copyable, τ_0_0 : ~Escapable> (@in Optional<τ_0_0>) -> @lifetime(copy 0) @out τ_0_0
// CHECK:   [[REG11:%.*]] = load [trivial] [[REG8]]
// CHECK:   [[REG12:%.*]] = function_ref @$sSpsRi_zrlE7pointeexvlu : $@convention(method) <τ_0_0 where τ_0_0 : ~Copyable> (UnsafeMutablePointer<τ_0_0>) -> UnsafePointer<τ_0_0>
// CHECK:   [[REG13:%.*]] = apply [[REG12]]<Element>([[REG11]]) : $@convention(method) <τ_0_0 where τ_0_0 : ~Copyable> (UnsafeMutablePointer<τ_0_0>) -> UnsafePointer<τ_0_0>
// CHECK:   [[REG14:%.*]] = struct_extract [[REG13]], #UnsafePointer._rawValue
// CHECK:   [[REG15:%.*]] = pointer_to_address [[REG14]] to [strict] $*Element
// CHECK:   [[REG16:%.*]] = mark_dependence [unresolved] [[REG15]] on [[REG11]]
// CHECK:   [[REG17:%.*]] = begin_access [read] [unsafe] [[REG16]]
// CHECK:   end_access [[REG17]]
// CHECK:   dealloc_stack [[REG8]]
// CHECK:   dealloc_stack [[REG3]]
// CHECK:   return [[REG17]]
// CHECK: }

// CHECK-SIL: sil hidden [ossa] @$s15borrow_accessor14KlassBorrowLetC1kAA0C0Cvb : $@convention(method) (@guaranteed KlassBorrowLet) -> @guaranteed Klass {
// CHECK-SIL: bb0([[REG0:%.*]] : @guaranteed $KlassBorrowLet):
// CHECK-SIL:   [[REG2:%.*]] = ref_element_addr [[REG0]], #KlassBorrowLet._k
// CHECK-SIL:   [[REG3:%.*]] = load_borrow [[REG2]]
// CHECK-SIL:   return_borrow [[REG3]] from_scopes ([[REG3]])
// CHECK-SIL: }

// CHECK-SIL: sil hidden [ossa] @$s15borrow_accessor20KlassBorrowGlobalLetC1kAA0C0Cvb : $@convention(method) (@guaranteed KlassBorrowGlobalLet) -> @guaranteed Klass {
// CHECK-SIL: bb0([[REG0:%.*]] : @guaranteed $KlassBorrowGlobalLet):
// CHECK-SIL:   [[REG1:%.*]] = global_addr @$s15borrow_accessor12global_klassAA5KlassCvp : $*Klass
// CHECK-SIL:   [[REG3:%.*]] = load_borrow [[REG1]]
// CHECK-SIL:   return_borrow [[REG3]] from_scopes ([[REG3]])
// CHECK-SIL: }

// CHECK-SIL: sil hidden [ossa] @$s15borrow_accessor21KlassBorrowMutateUMBPC5firstxvb : $@convention(method) <Element> (@guaranteed KlassBorrowMutateUMBP<Element>) -> @guaranteed_address Element {
// CHECK-SIL: bb0([[REG0:%.*]] : @guaranteed $KlassBorrowMutateUMBP<Element>):
// CHECK-SIL:   [[REG2:%.*]] = ref_element_addr [[REG0]], #KlassBorrowMutateUMBP._storage
// CHECK-SIL:   [[REG3:%.*]] = alloc_stack $Optional<UnsafeMutablePointer<Element>>
// CHECK-SIL:   [[REG4:%.*]] = load [trivial] [[REG2]]
// CHECK-SIL:   [[REG5:%.*]] = function_ref @$sSr11baseAddressSpyxGSgvg : $@convention(method) <τ_0_0 where τ_0_0 : ~Copyable> (UnsafeMutableBufferPointer<τ_0_0>) -> Optional<UnsafeMutablePointer<τ_0_0>>
// CHECK-SIL:   [[REG6:%.*]] = apply [[REG5]]<Element>([[REG4]]) : $@convention(method) <τ_0_0 where τ_0_0 : ~Copyable> (UnsafeMutableBufferPointer<τ_0_0>) -> Optional<UnsafeMutablePointer<τ_0_0>>
// CHECK-SIL:   store [[REG6]] to [trivial] [[REG3]]
// CHECK-SIL:   [[LOADED_OPT:%.*]] = load [trivial] [[REG3]]
// CHECK-SIL:   [[REG8:%.*]] = alloc_stack $UnsafeMutablePointer<Element>
// CHECK-SIL:   [[IN_OPT:%.*]] = alloc_stack $Optional<UnsafeMutablePointer<Element>>
// CHECK-SIL:   store [[LOADED_OPT]] to [trivial] [[IN_OPT]]
// CHECK-SIL:   [[REG9:%.*]] = function_ref @$sSq17unsafelyUnwrappedxvg : $@convention(method) <τ_0_0 where τ_0_0 : ~Copyable, τ_0_0 : ~Escapable> (@in Optional<τ_0_0>) -> @lifetime(copy 0) @out τ_0_0
// CHECK-SIL:   [[REG10:%.*]] = apply [[REG9]]<UnsafeMutablePointer<Element>>([[REG8]], [[IN_OPT]]) : $@convention(method) <τ_0_0 where τ_0_0 : ~Copyable, τ_0_0 : ~Escapable> (@in Optional<τ_0_0>) -> @lifetime(copy 0) @out τ_0_0
// CHECK-SIL:   [[REG11:%.*]] = load [trivial] [[REG8]]
// CHECK-SIL:   [[REG12:%.*]] = function_ref @$sSpsRi_zrlE7pointeexvlu : $@convention(method) <τ_0_0 where τ_0_0 : ~Copyable> (UnsafeMutablePointer<τ_0_0>) -> UnsafePointer<τ_0_0>
// CHECK-SIL:   [[REG13:%.*]] = apply [[REG12]]<Element>([[REG11]]) : $@convention(method) <τ_0_0 where τ_0_0 : ~Copyable> (UnsafeMutablePointer<τ_0_0>) -> UnsafePointer<τ_0_0>
// CHECK-SIL:   [[REG14:%.*]] = struct_extract [[REG13]], #UnsafePointer._rawValue
// CHECK-SIL:   [[REG15:%.*]] = pointer_to_address [[REG14]] to [strict] $*Element
// CHECK-SIL:   [[REG16:%.*]] = mark_dependence [unresolved] [[REG15]] on [[REG11]]
// CHECK-SIL:   [[REG17:%.*]] = begin_access [read] [unsafe] [[REG16]]
// CHECK-SIL:   end_access [[REG17]]
// CHECK-SIL:   dealloc_stack [[REG8]]
// CHECK-SIL:   dealloc_stack [[REG3]]
// CHECK-SIL:   return [[REG17]]
// CHECK-SIL: }

// CHECK-SIL: sil hidden [ossa] @$s15borrow_accessor21KlassBorrowMutateUMBPC5firstxvz : $@convention(method) <Element> (@guaranteed KlassBorrowMutateUMBP<Element>) -> @inout Element {
// CHECK-SIL: bb0([[REG0:%.*]] : @guaranteed $KlassBorrowMutateUMBP<Element>):
// CHECK-SIL:   [[REG2:%.*]] = ref_element_addr [[REG0]], #KlassBorrowMutateUMBP._storage
// CHECK-SIL:   [[REG3:%.*]] = alloc_stack $Optional<UnsafeMutablePointer<Element>>
// CHECK-SIL:   [[REG4:%.*]] = load [trivial] [[REG2]]
// CHECK-SIL:   [[REG5:%.*]] = function_ref @$sSr11baseAddressSpyxGSgvg : $@convention(method) <τ_0_0 where τ_0_0 : ~Copyable> (UnsafeMutableBufferPointer<τ_0_0>) -> Optional<UnsafeMutablePointer<τ_0_0>>
// CHECK-SIL:   [[REG6:%.*]] = apply [[REG5]]<Element>([[REG4]]) : $@convention(method) <τ_0_0 where τ_0_0 : ~Copyable> (UnsafeMutableBufferPointer<τ_0_0>) -> Optional<UnsafeMutablePointer<τ_0_0>>
// CHECK-SIL:   store [[REG6]] to [trivial] [[REG3]]
// CHECK-SIL:   [[REG8:%.*]] = alloc_stack $UnsafeMutablePointer<Element>
// CHECK-SIL:   [[LOADED_OPT:%.*]] = load [trivial] [[REG3]]
// CHECK-SIL:   [[IN_OPT:%.*]] = alloc_stack $Optional<UnsafeMutablePointer<Element>>
// CHECK-SIL:   store [[LOADED_OPT]] to [trivial] [[IN_OPT]]
// CHECK-SIL:   [[REG9:%.*]] = function_ref @$sSq17unsafelyUnwrappedxvg : $@convention(method) <τ_0_0 where τ_0_0 : ~Copyable, τ_0_0 : ~Escapable> (@in Optional<τ_0_0>) -> @lifetime(copy 0) @out τ_0_0
// CHECK-SIL:   [[REG10:%.*]] = apply [[REG9]]<UnsafeMutablePointer<Element>>([[REG8]], [[IN_OPT]]) : $@convention(method) <τ_0_0 where τ_0_0 : ~Copyable, τ_0_0 : ~Escapable> (@in Optional<τ_0_0>) -> @lifetime(copy 0) @out τ_0_0
// CHECK-SIL:   [[REG11:%.*]] = load [trivial] [[REG8]]
// CHECK-SIL:   [[REG12:%.*]] = function_ref @$sSpsRi_zrlE7pointeexvlu : $@convention(method) <τ_0_0 where τ_0_0 : ~Copyable> (UnsafeMutablePointer<τ_0_0>) -> UnsafePointer<τ_0_0>
// CHECK-SIL:   [[REG13:%.*]] = apply [[REG12]]<Element>([[REG11]]) : $@convention(method) <τ_0_0 where τ_0_0 : ~Copyable> (UnsafeMutablePointer<τ_0_0>) -> UnsafePointer<τ_0_0>
// CHECK-SIL:   [[REG14:%.*]] = struct_extract [[REG13]], #UnsafePointer._rawValue
// CHECK-SIL:   [[REG15:%.*]] = pointer_to_address [[REG14]] to [strict] $*Element
// CHECK-SIL:   [[REG16:%.*]] = mark_dependence [unresolved] [[REG15]] on [[REG11]]
// CHECK-SIL:   [[REG17:%.*]] = begin_access [read] [unsafe] [[REG16]]
// CHECK-SIL:   end_access [[REG17]]
// CHECK-SIL:   dealloc_stack [[REG8]]
// CHECK-SIL:   dealloc_stack [[REG3]]
// CHECK-SIL:   return [[REG17]]
// CHECK-SIL: }


// Forwarding a mutate accessor through a subscript on a stored property.
// The subscript's base is wrapped in an implicit InOutExpr.
public struct SubscriptBaseWrapper {
  var _w = Wrapper()

  var k: Klass {
    borrow {
      return _w[0]
    }
    mutate {
      return &_w[0]
    }
  }
}

public struct NCSubscriptBaseWrapper: ~Copyable {
  var _w = NCWrapper()

  var nc: NC {
    borrow {
      return _w[0]
    }
    mutate {
      return &_w[0]
    }
  }
}

// Switching over a noncopyable enum produced by a borrow accessor performs a
// borrowing switch (https://github.com/swiftlang/swift/issues/92757).
public enum NCEnum: ~Copyable {
  case a(NC)
  case b
}

public enum GenNCEnum<T>: ~Copyable {
  case a(T)
  case b
}

func borrowGeneric<T>(_ t: borrowing T) {}

public struct NCEnumWrapper: ~Copyable {
  var _e: NCEnum

  subscript(i: Int) -> NCEnum {
    borrow {
      return _e
    }
  }

  var e: NCEnum {
    borrow {
      return _e
    }
  }
}

public struct GenNCEnumWrapper<T>: ~Copyable {
  var _e: GenNCEnum<T>

  subscript(i: Int) -> GenNCEnum<T> {
    borrow {
      return _e
    }
  }
}

// CHECK-LABEL: sil hidden [ossa] @$s15borrow_accessor21switchBorrowSubscriptyyAA13NCEnumWrapperVF :
// CHECK:         [[F:%.*]] = function_ref @$s15borrow_accessor13NCEnumWrapperVyAA0C0OSicib :
// CHECK:         [[RES:%.*]] = apply [[F]]({{.*}}) : {{.*}} -> @guaranteed NCEnum
// CHECK:         [[COPY:%.*]] = copy_value [[RES]]
// CHECK:         [[MARK:%.*]] = mark_unresolved_non_copyable_value [no_consume_or_assign] [[COPY]]
// CHECK:         [[BORROW:%.*]] = begin_borrow [[MARK]]
// CHECK:         [[FIXED:%.*]] = begin_borrow [fixed] [[BORROW]]
// CHECK:         switch_enum [[FIXED]], case #NCEnum.a!enumelt: {{bb[0-9]+}}, case #NCEnum.b!enumelt: {{bb[0-9]+}}
// CHECK-LABEL: } // end sil function '$s15borrow_accessor21switchBorrowSubscriptyyAA13NCEnumWrapperVF'
func switchBorrowSubscript(_ w: borrowing NCEnumWrapper) {
  switch w[0] {
  case .a(let nc):
    use(nc)
  case .b:
    break
  }
}

// CHECK-LABEL: sil hidden [ossa] @$s15borrow_accessor20switchBorrowPropertyyyAA13NCEnumWrapperVF :
// CHECK:         [[F:%.*]] = function_ref @$s15borrow_accessor13NCEnumWrapperV1eAA0C0Ovb :
// CHECK:         [[RES:%.*]] = apply [[F]]({{.*}}) : {{.*}} -> @guaranteed NCEnum
// CHECK:         [[COPY:%.*]] = copy_value [[RES]]
// CHECK:         [[MARK:%.*]] = mark_unresolved_non_copyable_value [no_consume_or_assign] [[COPY]]
// CHECK:         [[BORROW:%.*]] = begin_borrow [[MARK]]
// CHECK:         [[FIXED:%.*]] = begin_borrow [fixed] [[BORROW]]
// CHECK:         switch_enum [[FIXED]], case #NCEnum.a!enumelt: {{bb[0-9]+}}, case #NCEnum.b!enumelt: {{bb[0-9]+}}
// CHECK-LABEL: } // end sil function '$s15borrow_accessor20switchBorrowPropertyyyAA13NCEnumWrapperVF'
func switchBorrowProperty(_ w: borrowing NCEnumWrapper) {
  switch w.e {
  case .a(let nc):
    use(nc)
  case .b:
    break
  }
}

// CHECK-LABEL: sil hidden [ossa] @$s15borrow_accessor28switchBorrowGenericSubscriptyyAA16GenNCEnumWrapperVyxGlF :
// CHECK:         [[F:%.*]] = function_ref @$s15borrow_accessor16GenNCEnumWrapperVyAA0cD0OyxGSicib :
// CHECK:         [[RES:%.*]] = apply [[F]]<T>({{.*}}) : {{.*}} -> @guaranteed_address GenNCEnum<τ_0_0>
// CHECK:         [[MARK:%.*]] = mark_unresolved_non_copyable_value [no_consume_or_assign] [[RES]]
// CHECK:         [[ACCESS:%.*]] = begin_access [read] [static] [no_nested_conflict] [[MARK]]
// CHECK:         switch_enum_addr [[ACCESS]], case #GenNCEnum.a!enumelt: {{bb[0-9]+}}, case #GenNCEnum.b!enumelt: {{bb[0-9]+}}
// CHECK-LABEL: } // end sil function '$s15borrow_accessor28switchBorrowGenericSubscriptyyAA16GenNCEnumWrapperVyxGlF'
func switchBorrowGenericSubscript<T>(_ w: borrowing GenNCEnumWrapper<T>) {
  switch w[0] {
  case .a(let t):
    borrowGeneric(t)
  case .b:
    break
  }
}
