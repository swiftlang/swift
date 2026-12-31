// RUN: %target-run-simple-swift(-I %S/Inputs -cxx-interoperability-mode=default -enable-experimental-feature CollectionLiteralsWithOwnership -parse-as-library) | %FileCheck %s
// RUN: %target-swift-frontend -dump-ast -I %S/Inputs -cxx-interoperability-mode=default -enable-experimental-feature CollectionLiteralsWithOwnership -parse-as-library %s > %t.ast
// RUN: %FileCheck %s --check-prefix=AST < %t.ast

// REQUIRES: executable_test
// REQUIRES: swift_feature_CollectionLiteralsWithOwnership
// REQUIRES: OS=macosx || OS=linux-gnu
// UNSUPPORTED: LinuxDistribution=fedora-41
// UNSUPPORTED: LinuxDistribution=rhel-10.1
// UNSUPPORTED: LinuxDistribution=rhel-10.2
// UNSUPPORTED: LinuxDistribution=ubuntu-26.04
// UNSUPPORTED: use_os_stdlib
// UNSUPPORTED: back_deployment_runtime

// Array literals of C++ vectors and sets use the CxxVector and CxxSet
// ExpressibleByConsumingArrayLiteral initializers, which add each element to
// the C++ container directly instead of building an intermediate Swift array.
// The synthesized conformance is only available where the protocol is, but
// the initializers are available everywhere, so array literals use them even
// with a deployment target that predates the protocol.

import StdVector
import StdSet
import CxxStdlib
import Cxx

// AST-LABEL: func_decl{{.*}}"vectorLiterals()"
// AST: array_expr{{.*}}initializer="Cxx.(file).CxxVector extension.init(arrayLiteralCapacity:initializingByAppendingWith:)
@available(SwiftStdlib 6.6, *)
func vectorLiterals() {
  let v: Vector = [1, 2, 3]
  print("vector:", v.size(), Array(v))
  let empty: Vector = []
  print("empty vector:", empty.size())
}

// AST-LABEL: func_decl{{.*}}"setLiterals()"
// AST: array_expr{{.*}}initializer="Cxx.(file).CxxSet extension.init(arrayLiteralCapacity:initializingByAppendingWith:)
@available(SwiftStdlib 6.6, *)
func setLiterals() {
  let s: SetOfCInt = [5, 1, 3, 1]
  print("set:", s.size(), s.contains(1), s.contains(3), s.contains(5),
        s.contains(2))
  let u: UnorderedSetOfCInt = [2, 4, 4]
  print("unordered set:", u.size())
  let m: MultisetOfCInt = [1, 1, 3]
  print("multiset:", m.size())
}

@main
struct Main {
  static func main() {
    guard #available(SwiftStdlib 6.6, *) else {
      fatalError("requires the Swift 6.6 standard library")
    }

    // CHECK: vector: 3 [1, 2, 3]
    // CHECK-NEXT: empty vector: 0
    vectorLiterals()

    // CHECK-NEXT: set: 3 true true true false
    // CHECK-NEXT: unordered set: 2
    // CHECK-NEXT: multiset: 3
    setLiterals()
  }
}
