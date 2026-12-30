// RUN: %empty-directory(%t)
// RUN: %target-swift-frontend -dump-ast -parse-as-library -disable-availability-checking -enable-experimental-feature CollectionLiteralsWithOwnership %s | %FileCheck %s --check-prefix=AST
// RUN: %target-build-swift %s -parse-as-library -Xfrontend -disable-availability-checking -enable-experimental-feature CollectionLiteralsWithOwnership -Onone -o %t/OptionSetLiterals.exe
// RUN: %target-codesign %t/OptionSetLiterals.exe
// RUN: %target-run %t/OptionSetLiterals.exe | %FileCheck %s

// UNSUPPORTED: use_os_stdlib
// UNSUPPORTED: back_deployment_runtime
// REQUIRES: executable_test
// REQUIRES: backtracing
// REQUIRES: swift_feature_CollectionLiteralsWithOwnership
// REQUIRES: OS=macosx || OS=linux-gnu || OS=windows-msvc || OS=linux-android || OS=linux-androideabi

// Array literals of the Runtime module's option sets use SetAlgebra's
// ExpressibleByConsumingArrayLiteral initializer.

@_spi(Formatting) import Runtime

// AST-LABEL: func_decl{{.*}}"symbolicationOptions()"
// AST: array_expr{{.*}}initializer="Swift.(file).SetAlgebra extension.init(arrayLiteralCapacity:initializingByAppendingWith:)
func symbolicationOptions() -> Backtrace.SymbolicationOptions {
  [.showInlineFrames, .showSourceLocations]
}

// AST-LABEL: func_decl{{.*}}"sectionCharacteristics()"
// AST: array_expr{{.*}}initializer="Swift.(file).SetAlgebra extension.init(arrayLiteralCapacity:initializingByAppendingWith:)
func sectionCharacteristics() -> SectionCharacteristics {
  [.code, .initializedData]
}

// AST-LABEL: func_decl{{.*}}"formatterOptions()"
// AST: array_expr{{.*}}initializer="Swift.(file).SetAlgebra extension.init(arrayLiteralCapacity:initializingByAppendingWith:)
func formatterOptions() -> BacktraceJSONFormatterOptions {
  [.demangle, .sanitize, .demangle]
}

@main
struct OptionSetLiterals {
  static func main() {
    // CHECK: symbolication: true true false
    let s = symbolicationOptions()
    print("symbolication:", s.contains(.showInlineFrames),
          s.contains(.showSourceLocations), s.contains(.useSymbolCache))

    // CHECK-NEXT: section: true true false
    let c = sectionCharacteristics()
    print("section:", c.contains(.code), c.contains(.initializedData),
          c.contains(.noPad))

    // CHECK-NEXT: formatter: 6
    print("formatter:", formatterOptions().rawValue)

    // CHECK-NEXT: empty: true
    let empty: SectionCharacteristics = []
    print("empty:", empty.isEmpty)
  }
}
