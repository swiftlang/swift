// REQUIRES: swift_swift_parser, executable_test
// REQUIRES: swift_feature_CollectionLiteralsWithOwnership
// UNSUPPORTED: use_os_stdlib
// UNSUPPORTED: back_deployment_runtime

// RUN: %empty-directory(%t)
// RUN: %host-build-swift -emit-library -o %t/%target-library-name(MacroDefinition) -module-name=MacroDefinition %S/Inputs/syntax_macro_definitions.swift -g -no-toolchain-stdlib-rpath
// RUN: %target-build-swift -enable-experimental-feature CollectionLiteralsWithOwnership -parse-as-library -load-plugin-library %t/%target-library-name(MacroDefinition) %s -o %t/main -module-name MacroUser -Xfrontend -sil-verify-all
// RUN: %target-codesign %t/main
// RUN: %target-run %t/main | %FileCheck %s

// Macro expansions inside the elements of array literals that use
// ExpressibleByConsumingArrayLiteral, whose elements are moved into an implicit
// closure. Mangling a macro expansion within a closure assigns discriminators
// to the closures of the enclosing function, which must stay unique when an
// 'async' element moves the elements back out of the implicit closure.

@freestanding(expression) macro stringify<T>(_ value: T) -> (T, String) = #externalMacro(module: "MacroDefinition", type: "StringifyMacro")

func apply(_ f: () -> Int) -> Int { f() }
func asyncInt(_ n: Int) async -> Int { n }

@available(SwiftStdlib 6.6, *)
func macroInElement(_ base: Int) -> UniqueArray<Int> {
  let before = apply { base + 100 }
  let a: UniqueArray<Int> = [#stringify(base + 1).0, apply { base + 2 }]
  let after = apply { base + 200 }
  print("macroInElement:", before, a[0], a[1], after)
  return a
}

@available(SwiftStdlib 6.6, *)
func macroInClosureInElement(_ base: Int) -> UniqueArray<Int> {
  let before = apply { base + 100 }
  let a: UniqueArray<Int> =
    [apply { #stringify(base + 1).0 }, apply { base + 2 }]
  let after = apply { base + 200 }
  print("macroInClosureInElement:", before, a[0], a[1], after)
  return a
}

// The 'async' element falls back to Set's ExpressibleByArrayLiteral
// initializer, which moves the element closures back into the function.
@available(SwiftStdlib 6.6, *)
func macroInClosureWithFallback(_ base: Int) async -> Set<Int> {
  let before = apply { base + 100 }
  let s: Set<Int> =
    [apply { #stringify(base + 1).0 }, await asyncInt(2), apply { base + 3 }]
  let after = apply { base + 200 }
  print("macroInClosureWithFallback:", before, s.sorted(), after)
  return s
}

@main
struct Main {
  static func main() async {
    guard #available(SwiftStdlib 6.6, *) else {
      fatalError("requires the Swift 6.6 standard library")
    }

    // CHECK: macroInElement: 110 11 12 210
    _ = macroInElement(10)

    // CHECK-NEXT: macroInClosureInElement: 110 11 12 210
    _ = macroInClosureInElement(10)

    // CHECK-NEXT: macroInClosureWithFallback: 110 [2, 11, 13] 210
    _ = await macroInClosureWithFallback(10)
  }
}
