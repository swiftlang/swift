// RUN: %target-swift-emit-silgen-ossa -o /dev/null -enable-sil-opaque-values -enable-experimental-feature AddressableTypes -enable-experimental-feature Lifetimes %s

// RUN: %target-swift-emit-silgen -enable-experimental-feature AddressableTypes -enable-experimental-feature Lifetimes %s | %FileCheck %s

// REQUIRES: swift_feature_AddressableTypes
// REQUIRES: swift_feature_Lifetimes

@_addressableForDependencies
struct Foo { var x: String }

struct Bar { var foo: Foo }

struct Dep: ~Escapable {
    var x: Int = 0

    @_lifetime(immortal)
    init() { }
}

// CHECK-LABEL: sil {{.*}}@$s{{.*}}12dependencyOn3foo{{.*}} :
// CHECK-SAME:    (@in_guaranteed Foo) -> 
@_lifetime(borrow foo)
func dependencyOn(foo: Foo) -> Dep {
    // CHECK-NOT: load_borrow
}
// CHECK-LABEL: sil {{.*}}@$s{{.*}}12dependencyOn3bar{{.*}} :
// CHECK-SAME:    (@in_guaranteed Bar) -> 
@_lifetime(borrow bar)
func dependencyOn(bar: Bar) -> Dep {
    // CHECK-NOT: load_borrow
}

// CHECK-LABEL: sil {{.*}}@$s{{.*}}12dependencyOn3foo6butNot{{.*}} :
// CHECK-SAME:    (@in_guaranteed Foo, @guaranteed Foo) -> 
@_lifetime(borrow foo)
func dependencyOn(foo: Foo, butNot _: Foo) -> Dep {
    // CHECK: bb0(%0 : $*Foo,
    // CHECK:   apply {{.*}}(%0)
    return dependencyOn(foo: foo)
}

// CHECK-LABEL: sil {{.*}}@$s{{.*}}12dependencyOn3bar6butNot{{.*}} :
// CHECK-SAME:    (@in_guaranteed Bar, @guaranteed Bar) -> 
@_lifetime(borrow bar)
func dependencyOn(bar: Bar, butNot _: Bar) -> Dep {
    // CHECK: bb0(%0 : $*Bar,
    // CHECK:   apply {{.*}}(%0)
    return dependencyOn(bar: bar)
}

extension Foo {
    // CHECK-LABEL: sil {{.*}}@$s{{.*}}3FooV16dependencyOnSelf{{.*}} :
    // CHECK-SAME:    (@in_guaranteed Foo) -> 
    @_lifetime(borrow self)
    func dependencyOnSelf() -> Dep {
        // CHECK-NOT: load_borrow
    }

    // CHECK-LABEL: sil {{.*}}@$s{{.*}}3FooV16dependencyOnSelf6butNot{{.*}} :
    // CHECK-SAME:    (@guaranteed Foo, @in_guaranteed Foo) -> 
    @_lifetime(borrow self)
    func dependencyOnSelf(butNot _: Foo) -> Dep {
        // CHECK: bb0({{.*}}, %1 : $*Foo)
        // CHECK:   apply {{.*}}(%1)
        return dependencyOnSelf()
    }

    // CHECK-LABEL: sil {{.*}}@$s{{.*}}3FooV19dependencyNotOnSelf{{.*}} :
    // CHECK-SAME:    (@in_guaranteed Foo, @guaranteed Foo) -> 
    @_lifetime(borrow foo)
    func dependencyNotOnSelf(butOn foo: Foo) -> Dep {
        // CHECK: bb0(%0 : $*Foo,
        // CHECK:   apply {{.*}}(%0)
        return foo.dependencyOnSelf()
    }
}

extension Bar {
    // CHECK-LABEL: sil {{.*}}@$s{{.*}}3BarV16dependencyOnSelf{{.*}} :
    // CHECK-SAME:    (@in_guaranteed Bar) -> 
    @_lifetime(borrow self)
    func dependencyOnSelf() -> Dep {
    }

    // CHECK-LABEL: sil {{.*}}@$s{{.*}}3BarV16dependencyOnSelf6butNot{{.*}} :
    // CHECK-SAME:    (@guaranteed Bar, @in_guaranteed Bar) -> 
    @_lifetime(borrow self)
    func dependencyOnSelf(butNot _: Bar) -> Dep {
        // CHECK: bb0({{.*}}, %1 : $*Bar)
        // CHECK:   apply {{.*}}(%1)
        return dependencyOnSelf()
    }

    // CHECK-LABEL: sil {{.*}}@$s{{.*}}3BarV19dependencyNotOnSelf{{.*}} :
    // CHECK-SAME:    (@in_guaranteed Bar, @guaranteed Bar) -> 
    @_lifetime(borrow bar)
    func dependencyNotOnSelf(butOn bar: Bar) -> Dep {
        // CHECK: bb0(%0 : $*Bar,
        // CHECK:   apply {{.*}}(%0)
        return bar.dependencyOnSelf()
    }
}

// CHECK-LABEL: sil {{.*}}@$s28addressable_for_dependencies14defaulArgument1iAA3DepVSi_tFfA_ :
// CHECK-SAME: $@convention(thin) () -> Int {

// CHECK-LABEL: sil {{.*}}@$s28addressable_for_dependencies14defaulArgument1iAA3DepVSi_tF :
// CHECK-SAME: $@convention(thin) (Int) -> @lifetime(borrow 0) @owned Dep {
@_lifetime(borrow i)
func defaulArgument(i: Int = 0) -> Dep {}

extension Foo {
    var dep: Dep {
        @_lifetime(borrow self)
        borrowing get { dependencyOnSelf() }
    }
}

// CHECK-LABEL: sil {{.*}}@$s{{.*}}9parenBase{{.*}} :
// CHECK-NOT:     copy_value
// CHECK:         [[BORROW:%.*]] = store_borrow %0 to
// CHECK:         apply {{.*}}([[BORROW]]) : {{.*}}(@in_guaranteed Foo)
func parenBase(_ foo: Foo) {
    _ = (foo).dep
}

// CHECK-LABEL: sil {{.*}}@$s{{.*}}7tryBase{{.*}} :
// CHECK-NOT:     copy_value
// CHECK:         [[BORROW:%.*]] = store_borrow %0 to
// CHECK:         apply {{.*}}([[BORROW]]) : {{.*}}(@in_guaranteed Foo)
func tryBase(_ foo: Foo) throws {
    _ = (try foo).dep
}

// CHECK-LABEL: sil {{.*}}@$s{{.*}}8tryInout{{.*}} :
// CHECK:         [[ACCESS:%.*]] = begin_access [read]
// CHECK-NOT:     load
// CHECK-NOT:     alloc_stack
// CHECK:         apply {{.*}}([[ACCESS]]) : {{.*}}(@in_guaranteed Foo)
func tryInout(_ foo: inout Foo) throws {
    _ = (try foo).dep
}
