// RUN: %target-swift-emit-silgen -Xllvm -sil-print-types -enable-sil-opaque-values %s | %FileCheck %s --check-prefix=OV
// RUN: %target-swift-emit-silgen -Xllvm -sil-print-types %s | %FileCheck %s --check-prefix=ADDR
// RUN: %target-swift-frontend -emit-ir -enable-sil-opaque-values %s -o /dev/null

// A scalar `unconditional_checked_cast` records the formal type of its source
// explicitly. Without it, the source formal type would be the AST type of the
// operand's lowered type, and for a function-typed source that is a lowered
// SILFunctionType. AddressLowering copies the source formal type into the
// `unconditional_checked_cast_addr` it rewrites the cast to, and IRGen aborts
// ("Cannot emit metadata for type") when it asks for the metadata of that
// lowered function type. The -emit-ir RUN line is the test: it aborts if the
// cast ever carries a lowered function type again.

// OV-LABEL: sil hidden [ossa] [opaque] @$s{{.*}}12forceGeneric{{.*}} :
// OV:         unconditional_checked_cast @Sendable (V) -> N in {{%.*}} : $
//
// ADDR-LABEL: sil hidden [ossa] @$s{{.*}}12forceGeneric{{.*}} :
// ADDR:         unconditional_checked_cast_addr @Sendable (V) -> N in {{%.*}} : $*{{.*}} to @Sendable (V) -> () in {{%.*}} : $*{{.*}}
func forceGeneric<V, N>(_ f: @escaping @Sendable (V) -> N) -> @Sendable (V) -> Void {
  return f as! @Sendable (V) -> Void
}

// A concrete function source records its formal type too.
//
// OV-LABEL: sil hidden [ossa] [opaque] @$s{{.*}}13forceConcrete{{.*}} :
// OV:         unconditional_checked_cast (Int) -> Int in {{%.*}} : $
func forceConcrete(_ f: @escaping (Int) -> Int) -> (Int) -> Void {
  return f as! (Int) -> Void
}

// OV-LABEL: sil hidden [ossa] [opaque] @$s{{.*}}15forceOptionalFn{{.*}} :
// OV:         unconditional_checked_cast {{.*}}(V) -> N{{.*}} in {{%.*}} : $
func forceOptionalFn<V, N>(_ f: ((V) -> N)?) -> ((V) -> Void)? {
  return f as! ((V) -> Void)?
}

// Conditional casts already record an explicit source formal type.
//
// OV-LABEL: sil hidden [ossa] [opaque] @$s{{.*}}10tryGeneric{{.*}} :
// OV:         checked_cast_br @Sendable (V) -> N in {{%.*}} : $@Sendable
func tryGeneric<V, N>(_ f: @escaping @Sendable (V) -> N) -> Bool {
  return (f as? @Sendable (V) -> Void) != nil
}

// OV-LABEL: sil hidden [ossa] [opaque] @$s{{.*}}9isGeneric{{.*}} :
// OV:         checked_cast_addr_br test_only @Sendable (V) -> N in {{%.*}} : $*@Sendable
func isGeneric<V, N>(_ f: @escaping @Sendable (V) -> N) -> Bool {
  return f is @Sendable (V) -> Void
}

// A source without a function type is unaffected.
//
// OV-LABEL: sil hidden [ossa] [opaque] @$s{{.*}}12forceFromAny{{.*}} :
// OV:         unconditional_checked_cast Any in {{%.*}} : $Any to Int
func forceFromAny(_ a: Any) -> Int {
  return a as! Int
}
