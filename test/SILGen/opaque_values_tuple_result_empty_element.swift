// RUN: %target-swift-frontend -emit-silgen -Xllvm -sil-print-types -enable-sil-opaque-values -sil-verify-all -module-name test %s | %FileCheck %s
// RUN: %target-swift-frontend -emit-sil -enable-sil-opaque-values -sil-verify-all -module-name test %s -o /dev/null
// RUN: %target-swift-frontend -emit-sil -sil-verify-all -module-name test %s -o /dev/null

// A closure passed to a generic function returns its result as a single
// '@out τ_0_0' whose substituted type is the whole tuple, including any '()'
// elements. Under opaque values the epilog block receives one argument per
// non-tuple leaf of that type ('()' has none), and the return value must be
// rebuilt from those leaves without losing the '()' elements.

func g<R>(_ body: () -> R) -> R { body() }

// One leaf, and the result type is a tuple: the leaf is not the whole value.
// CHECK-LABEL: sil private [closure] [ossa] [opaque] @$s4test{{[0-9]+}}trailingyyF{{.*}} : $@convention(thin) @substituted <τ_0_0> () -> @out τ_0_0 for <(Int, ())>
// CHECK:         [[E:%.*]] = tuple ()
// CHECK:         [[T:%.*]] = tuple ({{%.*}} : $Int, [[E]] : $())
// CHECK:         return [[T]] : $(Int, ())
func trailing() { _ = g { (1, ()) } }

// CHECK-LABEL: sil private [closure] [ossa] [opaque] @$s4test{{[0-9]+}}leadingyyF{{.*}} for <((), Int)>
// CHECK:         [[E:%.*]] = tuple ()
// CHECK:         [[T:%.*]] = tuple ([[E]] : $(), {{%.*}} : $Int)
// CHECK:         return [[T]] : $((), Int)
func leading() { _ = g { ((), 1) } }

// The '()' sits between two leaves.
// CHECK-LABEL: sil private [closure] [ossa] [opaque] @$s4test{{[0-9]+}}middleyyF{{.*}} for <(Int, (), Int)>
// CHECK:         [[E:%.*]] = tuple ()
// CHECK:         [[T:%.*]] = tuple ({{%.*}} : $Int, [[E]] : $(), {{%.*}} : $Int)
// CHECK:         return [[T]] : $(Int, (), Int)
func middle() { _ = g { (1, (), 2) } }

// Nested tuples: the rebuild must recurse.
// CHECK-LABEL: sil private [closure] [ossa] [opaque] @$s4test{{[0-9]+}}nestedyyF{{.*}} for <(Int, (Int, ()))>
// CHECK:         [[E:%.*]] = tuple ()
// CHECK:         [[INNER:%.*]] = tuple ({{%.*}} : $Int, [[E]] : $())
// CHECK:         [[T:%.*]] = tuple ({{%.*}} : $Int, [[INNER]] : $(Int, ()))
// CHECK:         return [[T]] : $(Int, (Int, ()))
func nested() { _ = g { (1, (2, ())) } }

// CHECK-LABEL: sil private [closure] [ossa] [opaque] @$s4test{{[0-9]+}}leadingNestedyyF{{.*}} for <((), (Int, ()))>
// CHECK:         return {{%.*}} : $((), (Int, ()))
func leadingNested() { _ = g { ((), (1, ())) } }

// A non-trivial (owned) leaf next to a '()'.
// CHECK-LABEL: sil private [closure] [ossa] [opaque] @$s4test{{[0-9]+}}stringyySSF{{.*}} for <(String, ())>
// CHECK:         return {{%.*}} : $(String, ())
func string(_ s: String) { _ = g { (s, ()) } }

// An address-only leaf next to a '()'.
// CHECK-LABEL: sil private [closure] [ossa] [opaque] @$s4test{{[0-9]+}}genericyyxlF{{.*}} -> @out (T, ())
// CHECK:         return {{%.*}} : $(T, ())
func generic<T>(_ t: T) { _ = g { (t, ()) } }

// Several returns merge in the epilog block, so the leaves arrive as block
// arguments instead of branch operands.
// CHECK-LABEL: sil private [closure] [ossa] [opaque] @$s4test{{[0-9]+}}twoReturns{{.*}} for <(Int, (), Int)>
// CHECK:       bb{{[0-9]+}}({{%.*}} : $Int, {{%.*}} : $Int):
// CHECK:         [[E:%.*]] = tuple ()
// CHECK:         [[T:%.*]] = tuple ({{%.*}} : $Int, [[E]] : $(), {{%.*}} : $Int)
// CHECK:         return [[T]] : $(Int, (), Int)
func twoReturns(_ c: Bool) {
  _ = g { () -> (Int, (), Int) in
    if c { return (1, (), 2) } else { return (3, (), 4) }
  }
}

// A result made only of '()' elements has no leaves at all, so the epilog block
// has no arguments and the whole value is built from empty tuples.
// CHECK-LABEL: sil private [closure] [ossa] [opaque] @$s4test{{[0-9]+}}allEmptyyyF{{.*}} for <((), ())>
// CHECK:         [[A:%.*]] = tuple ()
// CHECK:         [[B:%.*]] = tuple ()
// CHECK:         [[T:%.*]] = tuple ([[A]] : $(), [[B]] : $())
// CHECK:         return [[T]] : $((), ())
func allEmpty() { _ = g { ((), ()) } }

// CHECK-LABEL: sil private [closure] [ossa] [opaque] @$s4test{{[0-9]+}}nestedEmptyyyF{{.*}} for <((), ((), ()))>
// CHECK:         return {{%.*}} : $((), ((), ()))
func nestedEmpty() { _ = g { ((), ((), ())) } }

// Several returns of a leafless result: the epilog block takes no arguments.
// CHECK-LABEL: sil private [closure] [ossa] [opaque] @$s4test{{[0-9]+}}emptyTwoReturns{{.*}} for <((), ())>
// CHECK:       bb{{[0-9]+}}:
// CHECK:         [[T:%.*]] = tuple ({{%.*}} : $(), {{%.*}} : $())
// CHECK:         return [[T]] : $((), ())
func emptyTwoReturns(_ c: Bool) {
  _ = g { () -> ((), ()) in
    if c { return ((), ()) } else { return ((), ()) }
  }
}

// The epilog is still reached after a call to a '-> Never' function.
// CHECK-LABEL: sil private [closure] [ossa] [opaque] @$s4test{{[0-9]+}}emptyAfterFatalError{{.*}} for <((), ())>
// CHECK:         return {{%.*}} : $((), ())
func emptyAfterFatalError() { _ = g { () -> ((), ()) in fatalError() } }

// Control: a result that is just '()' is not a tuple of empty tuples, and keeps
// returning a single empty tuple.
// CHECK-LABEL: sil private [closure] [ossa] [opaque] @$s4test{{[0-9]+}}unityyF{{.*}} for <()>
// CHECK:         [[E:%.*]] = tuple ()
// CHECK-NEXT:    return [[E]] : $()
func unit() { g { } }

// An opaque result type is lowered, inside the function, to its underlying
// type. One that is revealed to '()' has no leaves, and one revealed to a tuple
// of empty tuples is built like any other. These are checked by the verifier.
func opaqueUnit() -> some Any { () }
func opaqueEmpties() -> some Any { ((), ()) }

// Controls: no '()' element, and unchanged by the rebuild.
// CHECK-LABEL: sil private [closure] [ossa] [opaque] @$s4test{{[0-9]+}}pairyyF{{.*}} for <(Int, Int)>
// CHECK-NOT:     tuple ()
// CHECK:         return {{%.*}} : $(Int, Int)
func pair() { _ = g { (1, 2) } }

// CHECK-LABEL: sil private [closure] [ossa] [opaque] @$s4test{{[0-9]+}}nestedPairyyF{{.*}} for <(Int, (Int, Int))>
// CHECK-NOT:     tuple ()
// CHECK:         return {{%.*}} : $(Int, (Int, Int))
func nestedPair() { _ = g { (1, (2, 3)) } }

// CHECK-LABEL: sil private [closure] [ossa] [opaque] @$s4test{{[0-9]+}}genericPair{{.*}} -> @out (T, Int)
// CHECK:         return {{%.*}} : $(T, Int)
func genericPair<T>(_ t: T) { _ = g { (t, 1) } }

// A single leaf that already is the whole result is returned as is.
// CHECK-LABEL: sil private [closure] [ossa] [opaque] @$s4test{{[0-9]+}}singleyyF{{.*}} for <Int>
// CHECK-NOT:     tuple
// CHECK:         return {{%.*}} : $Int
func single() { _ = g { 1 } }

// Functions with a concrete tuple result are lowered to one SIL result per
// element, so there is no '()' left to rebuild.
// CHECK-LABEL: sil hidden [ossa] [opaque] @$s4test{{[0-9]+}}plainSi_ytSityF : $@convention(thin) () -> (Int, Int)
func plain() -> (Int, (), Int) { (1, (), 2) }
