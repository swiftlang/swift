// RUN: %target-swift-emit-silgen -enable-sil-opaque-values -module-name main -target %target-swift-5.9-abi-triple %s | %FileCheck %s
// RUN: %target-swift-frontend -emit-sil -enable-sil-opaque-values -sil-verify-all -module-name main -target %target-swift-5.9-abi-triple %s -o /dev/null

// A capture whose type contains a pack is passed to the closure by address.

public struct Predicate<each Input> {
  var values: (repeat each Input)
  public func evaluate(_ input: repeat each Input) -> Bool { true }
}

func call<T>(_ body: (T) -> Bool, _ t: T) -> Bool { body(t) }

func escaping<T>(_ body: @escaping (T) -> Bool) -> (T) -> Bool { body }

// CHECK-LABEL: sil [ossa] [opaque] @$s4main18nonescapingCaptureySbAA9PredicateVyx_QPG_xtlF :
// CHECK:       bb0([[ARG:%.*]] : $*Predicate<T>,
// CHECK:         [[TEMP:%.*]] = alloc_stack $Predicate<T>
// CHECK:         copy_addr [[ARG]] to [init] [[TEMP]]
// CHECK:         partial_apply [callee_guaranteed] {{%.*}}<T>([[TEMP]])
// CHECK-LABEL: } // end sil function '$s4main18nonescapingCaptureySbAA9PredicateVyx_QPG_xtlF'
public func nonescapingCapture<T>(_ predicate: Predicate<T>, _ t: T) -> Bool {
  call({ predicate.evaluate($0) }, t)
}

// CHECK-LABEL: sil [ossa] [opaque] @$s4main15escapingCaptureySbxcAA9PredicateVyx_QPGlF :
// CHECK:       bb0([[ARG:%.*]] : $*Predicate<T>):
// CHECK:         [[TEMP:%.*]] = alloc_stack $Predicate<T>
// CHECK:         copy_addr [[ARG]] to [init] [[TEMP]]
// CHECK:         partial_apply [callee_guaranteed] {{%.*}}<T>([[TEMP]])
// CHECK-LABEL: } // end sil function '$s4main15escapingCaptureySbxcAA9PredicateVyx_QPGlF'
public func escapingCapture<T>(_ predicate: Predicate<T>) -> (T) -> Bool {
  escaping { predicate.evaluate($0) }
}

// CHECK-LABEL: sil private [closure] [ossa] [opaque] @$s4main15escapingCaptureySbxcAA9PredicateVyx_QPGlFSbxcfU_ :
// CHECK:       bb0({{%.*}} : @guaranteed $T, {{%.*}} : @closureCapture $*Predicate<T>):

// CHECK-LABEL: sil [ossa] [opaque] @$s4main15localLetCaptureySbxcxlF :
// CHECK:         [[TEMP:%.*]] = alloc_stack $Predicate<T>
// CHECK:         [[COPY:%.*]] = copy_value
// CHECK:         store [[COPY]] to [init] [[TEMP]]
// CHECK:         partial_apply [callee_guaranteed] {{%.*}}<T>([[TEMP]])
// CHECK-LABEL: } // end sil function '$s4main15localLetCaptureySbxcxlF'
public func localLetCapture<T>(_ t: T) -> (T) -> Bool {
  let predicate = Predicate<T>(values: t)
  return escaping { predicate.evaluate($0) }
}
