// RUN:  %target-swift-frontend -typecheck %s \
// RUN:  -enable-experimental-feature CustomAvailability \
// RUN:  -define-enabled-availability-domain A \
// RUN:  -define-enabled-availability-domain B \
// RUN:  -define-dynamic-versioned-availability-domain V=v_is_available \
// RUN:  -dump-availability-scopes > %t.dump 2>&1
// RUN: %FileCheck --strict-whitespace %s < %t.dump

// REQUIRES: swift_feature_CustomAvailability

// CHECK: {{^}}(root version={{.*}}
// CHECK: {{^}}  (decl version={{.*}} available=A decl=availableInA()
@available(A)
func availableInA() { }

// CHECK: {{^}}  (decl version={{.*}} unavailable=A decl=unavailableInA()
@available(A, unavailable)
func unavailableInA() { }

// CHECK: {{^}}  (decl version={{.*}} available=A,B decl=availableInAB()
@available(A)
@available(B)
func availableInAB() { }

// CHECK: {{^}}  (decl version={{.*}} decl=deprecatedInA()
@available(A, deprecated)
func deprecatedInA() { }

// CHECK: {{^}}  (condition_following_availability version={{.*}} available=A
// CHECK-NEXT: {{^}}  (if_then version={{.*}} available=A
// CHECK-NEXT: {{^}}    (decl_implicit version={{.*}} available=A decl=unannotatedFuncInIfThen()
// CHECK-NEXT: {{^}}      (decl version={{.*}} available=A decl=unannotatedFuncInIfThen()
// CHECK-NEXT: {{^}}    (decl_implicit version={{.*}} available=A decl=availableInBFuncInIfThen()
// CHECK-NEXT: {{^}}      (decl version={{.*}} available=A,B decl=availableInBFuncInIfThen()
// CHECK-NEXT: {{^}}    (decl_implicit version={{.*}} available=A decl=availableInAFuncInIfThen()
// CHECK-NEXT: {{^}}      (decl version={{.*}} available=A decl=availableInAFuncInIfThen()
// CHECK-NEXT: {{^}}    (decl_implicit version={{.*}} available=A decl=unavailableInAFuncInIfThen()
// CHECK-NEXT: {{^}}      (decl version={{.*}} unavailable=A decl=unavailableInAFuncInIfThen()
// CHECK-NEXT: {{^}}    (decl_implicit version={{.*}} available=A decl=AvailableInBStructInIfThen
// CHECK-NEXT: {{^}}      (decl version={{.*}} available=A,B decl=AvailableInBStructInIfThen
// CHECK-NEXT: {{^}}        (decl version={{.*}} available=B unavailable=A decl=unavailableInAMethod()
// CHECK-NEXT: {{^}}  (condition_following_availability version={{.*}} available=A
// CHECK-NEXT: {{^}}  (guard_else version={{.*}} unavailable=A
// CHECK-NEXT: {{^}}  (guard_fallthrough version={{.*}} available=A
// CHECK-NEXT: {{^}}    (decl_implicit version={{.*}} available=A decl=funcInGuardFallthrough()
// CHECK-NEXT: {{^}}      (decl version={{.*}} available=A,B decl=funcInGuardFallthrough()

func localDeclsInAvailabilityScopes() {
  if #available(A) {
    func unannotatedFuncInIfThen() { }

    @available(B)
    func availableInBFuncInIfThen() { }

    @available(A)
    func availableInAFuncInIfThen() { }

    @available(A, unavailable)
    func unavailableInAFuncInIfThen() { }

    @available(B)
    struct AvailableInBStructInIfThen {
      func method() { }

      @available(A, unavailable)
      func unavailableInAMethod() { }
    }
  }

  guard #available(A) else { return }

  @available(B)
  func funcInGuardFallthrough() { }
}

// CHECK: {{^}}  (decl version={{.*}} available=V>=2.0 decl=availableInV2()
@available(V 2.0)
func availableInV2() { }

// CHECK: {{^}}  (decl version={{.*}} decl=deprecatedInV2()
@available(V, introduced: 1.0, deprecated: 2.0)
func deprecatedInV2() { }

// The false flow of a query in a versioned domain can't be represented unless
// the enclosing context constrains the domain, so it doesn't get a scope.

// CHECK: {{^}}  (condition_following_availability version=[[VERSION:[^ ]+]] available=V>=1.0
// CHECK-NEXT: {{^}}  (if_then version=[[VERSION]] available=V>=1.0
// CHECK-NEXT: {{^}}    (condition_following_availability version=[[VERSION]] available=V>=2.0
// CHECK-NEXT: {{^}}    (if_then version=[[VERSION]] available=V>=2.0
// CHECK-NEXT: {{^}}  (condition_following_availability version=[[VERSION]] available=V>=1.0
// CHECK-NEXT: {{^}}  (if_else version=[[VERSION]] available=V>=1.0
// CHECK-NEXT: {{^}}  (condition_following_availability version=[[VERSION]] available=V>=1.0
// CHECK-NEXT: {{^}}    (condition_following_availability version=[[VERSION]] available=V>=2.0
// CHECK-NEXT: {{^}}  (if_then version=[[VERSION]] available=V>=2.0
// CHECK-NEXT: {{^}}  (condition_following_availability version=[[VERSION]] available=V>=2.0
// CHECK-NEXT: {{^}}  (guard_fallthrough version=[[VERSION]] available=V>=2.0
func versionedQueries() {
  if #available(V 1.0) {
    if #available(V 2.0) {
    } else {
    }
  } else {
  }

  if #unavailable(V 1.0) {
  } else {
  }

  if #available(V 1.0), #available(V 2.0) {
  } else {
  }

  guard #available(V 2.0) else { return }
}

// CHECK-NEXT: {{^}}  (decl version=[[VERSION]] available=V>=2.0 decl=versionedQueriesInV2()
// CHECK-NEXT: {{^}}    (condition_following_availability version=[[VERSION]] available=V>=3.0
// CHECK-NEXT: {{^}}    (if_then version=[[VERSION]] available=V>=3.0
@available(V 2.0)
func versionedQueriesInV2() {
  if #available(V 3.0) {
  }
}
