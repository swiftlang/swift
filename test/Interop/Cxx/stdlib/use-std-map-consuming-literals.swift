// RUN: %target-run-simple-swift(-I %S/Inputs -cxx-interoperability-mode=default -enable-experimental-feature CollectionLiteralsWithOwnership -parse-as-library) | %FileCheck %s
// RUN: %target-swift-frontend -dump-ast -I %S/Inputs -cxx-interoperability-mode=default -enable-experimental-feature CollectionLiteralsWithOwnership -parse-as-library %s > %t.ast
// RUN: %if VENDOR=apple %{ %FileCheck %s --check-prefix=OLD-TARGET < %t.ast %} %else %{ %FileCheck %s --check-prefix=AST < %t.ast %}

// REQUIRES: executable_test
// REQUIRES: swift_feature_CollectionLiteralsWithOwnership
// UNSUPPORTED: use_os_stdlib
// UNSUPPORTED: back_deployment_runtime

// When the deployment target includes the Swift 6.6 standard library,
// dictionary literals of C++ maps use the CxxDictionary
// ExpressibleByConsumingDictionaryLiteral initializer, which adds each
// key-value pair to the C++ container directly instead of building an
// intermediate Swift array. Otherwise, they use
// ExpressibleByDictionaryLiteral. On Apple platforms, no deployment target
// includes the Swift 6.6 standard library yet.

import StdMap
import CxxStdlib
import Cxx

// AST-LABEL: func_decl{{.*}}"mapLiterals()"
// AST: dictionary_expr{{.*}}initializer="Cxx.(file).CxxDictionary extension.init(dictionaryLiteralCapacity:initializingByAppendingWith:)
// OLD-TARGET-LABEL: func_decl{{.*}}"mapLiterals()"
// OLD-TARGET: dictionary_expr{{.*}}initializer="Cxx.(file).CxxDictionary extension.init(dictionaryLiteral:)
@available(SwiftStdlib 6.6, *)
func mapLiterals() {
  let m: Map = [3: 30, 1: 10, 2: 20]
  print("map:", m.size(), m[1]!, m[2]!, m[3]!, m[4] == nil)

  // A later key-value pair replaces an earlier one with the same key.
  let dup: Map = [1: 10, 1: 11]
  print("duplicate keys:", dup.size(), dup[1]!)

  let empty: Map = [:]
  print("empty map:", empty.size())

  let u: UnorderedMap = [5: 50, 6: 60]
  print("unordered map:", u.size(), u[5]!, u[6]!)
}

@main
struct Main {
  static func main() {
    guard #available(SwiftStdlib 6.6, *) else {
      fatalError("requires the Swift 6.6 standard library")
    }

    // CHECK: map: 3 10 20 30 true
    // CHECK-NEXT: duplicate keys: 1 11
    // CHECK-NEXT: empty map: 0
    // CHECK-NEXT: unordered map: 2 50 60
    mapLiterals()
  }
}
