// RUN: %target-run-simple-swift | %FileCheck %s
// RUN: %target-run-simple-swift(-enable-experimental-feature CollectionLiteralsWithOwnership) | %FileCheck %s
// RUN: %target-run-simple-swift(-enable-experimental-feature CollectionLiteralsWithOwnership -O -Xfrontend -sil-verify-all) | %FileCheck %s

// REQUIRES: executable_test
// REQUIRES: swift_feature_CollectionLiteralsWithOwnership
// UNSUPPORTED: use_os_stdlib
// UNSUPPORTED: back_deployment_runtime

// An array literal whose elements don't throw calls a consuming array literal
// initializer whose thrown error type is 'Never', even within a function that
// throws a generic error type.

struct MyErr: Error {}

func count(_ s: Set<Int>) -> Int { s.count }

func generic<Failure: Error>(_: Failure.Type) throws(Failure) -> Int {
  count([1, 2, 3, 2])
}

// CHECK: generic: 3
print("generic:", try! generic(MyErr.self))
