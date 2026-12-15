// Embedded Swift computes the TBD file from the SIL after cross-module
// optimization, which can give strong definitions to internal declarations
// that serialized code refers to. The TBD file must list them, and it must
// match the IR exactly in both code generation models that can emit one.

// RUN: %empty-directory(%t)

// RUN: %target-swift-frontend -c -o %t/Lib.o %s -parse-as-library -module-name Lib -enable-experimental-feature Embedded -enable-experimental-feature CodeGenerationModel=interface -emit-tbd-path %t/Lib.tbd -tbd-install_name Lib -validate-tbd-against-ir=all
// RUN: %FileCheck -check-prefix INTERFACE %s < %t/Lib.tbd
// RUN: %target-swift-frontend -c -o %t/Lib.o %s -parse-as-library -module-name Lib -enable-experimental-feature Embedded -enable-experimental-feature CodeGenerationModel=interface -validate-tbd-against-ir=all -O
// RUN: %target-swift-frontend -c -o %t/Lib.o %s -parse-as-library -module-name Lib -enable-experimental-feature Embedded -enable-experimental-feature CodeGenerationModel=implementation -emit-tbd-path %t/Lib-impl.tbd -tbd-install_name Lib -validate-tbd-against-ir=all -O
// RUN: %FileCheck -check-prefix IMPLEMENTATION %s < %t/Lib-impl.tbd
// RUN: %target-swift-frontend -c -o %t/Lib.o %s -parse-as-library -module-name Lib -enable-experimental-feature Embedded -enable-experimental-feature CodeGenerationModel=implementation -validate-tbd-against-ir=all

// An emit-module job stops optimizing after serialization, which is where the
// symbols are computed, so it produces the same TBD file.
// RUN: %target-swift-frontend -emit-module -o %t/Lib.swiftmodule %s -parse-as-library -module-name Lib -enable-experimental-feature Embedded -enable-experimental-feature CodeGenerationModel=interface -emit-tbd-path %t/Lib-module.tbd -tbd-install_name Lib
// RUN: cmp %t/Lib.tbd %t/Lib-module.tbd

// Emitting a TBD file doesn't change the IR. (The IR names its output file.)
// RUN: %empty-directory(%t/no-tbd)
// RUN: %empty-directory(%t/tbd)
// RUN: %target-swift-frontend -emit-ir -o %t/no-tbd/Lib.ll %s -parse-as-library -module-name Lib -enable-experimental-feature Embedded -enable-experimental-feature CodeGenerationModel=interface -O -module-cache-path %t/mcp
// RUN: %target-swift-frontend -emit-ir -o %t/tbd/Lib.ll %s -parse-as-library -module-name Lib -enable-experimental-feature Embedded -enable-experimental-feature CodeGenerationModel=interface -O -module-cache-path %t/mcp -emit-tbd-path %t/Lib-O.tbd -tbd-install_name Lib
// RUN: sed -e 's|%t/[a-z-]*/Lib.ll|Lib.ll|' %t/no-tbd/Lib.ll > %t/no-tbd.ll
// RUN: sed -e 's|%t/[a-z-]*/Lib.ll|Lib.ll|' %t/tbd/Lib.ll > %t/tbd.ll
// RUN: cmp %t/no-tbd.ll %t/tbd.ll

// Without optimizing SIL, the symbols aren't known.
// RUN: not %target-swift-frontend -typecheck %s -parse-as-library -module-name Lib -enable-experimental-feature Embedded -enable-experimental-feature CodeGenerationModel=interface -emit-tbd-path %t/Lib-typecheck.tbd -tbd-install_name Lib 2>&1 | %FileCheck -check-prefix TYPECHECK %s
// RUN: not %target-swift-frontend -emit-silgen -o /dev/null %s -parse-as-library -module-name Lib -enable-experimental-feature Embedded -enable-experimental-feature CodeGenerationModel=interface -emit-tbd-path %t/Lib-silgen.tbd -tbd-install_name Lib 2>&1 | %FileCheck -check-prefix TYPECHECK %s

// The TBD file describes only this module's symbols.
// RUN: not %target-swift-frontend -c -o %t/Lib.o %s -parse-as-library -module-name Lib -enable-experimental-feature Embedded -enable-experimental-feature CodeGenerationModel=interface -emit-tbd-path %t/Lib-embed.tbd -tbd-install_name Lib -embed-tbd-for-module Swift 2>&1 | %FileCheck -check-prefix EMBED %s

// REQUIRES: swift_feature_Embedded
// REQUIRES: VENDOR=apple

// TYPECHECK: error: cannot emit a TBD file in Embedded Swift without optimizing SIL, which decides the symbols that the module defines
// EMBED: error: '-embed-tbd-for-module' is not supported in Embedded Swift

public protocol P {
  func f() -> Int
}

// The conformance of an internal type, which a public function exposes as an
// existential, along with the witness thunk that its witness table refers to.
// INTERFACE-DAG: "_$e3Lib8InternalVAA1PAAWP"
// INTERFACE-DAG: "_$e3Lib8InternalVAA1PA2aDP1fSiyFTW"
// INTERFACE-DAG: "_$e3Lib8InternalV1fSiyF"
struct Internal: P {
  var x: Int
  func f() -> Int { x &+ 1 }
}

// INTERFACE-DAG: "_$e3Lib13InternalClassC3getSiyF"
final class InternalClass {
  var v = 1
  init() {}
  func get() -> Int { v }
}

// The storage and addressor of an internal global variable that serialized
// code accesses, and in the implementation model its lazy initialization.
// INTERFACE-DAG: "_$e3Lib14internalGlobalAA13InternalClassCvp"
// INTERFACE-DAG: "_$e3Lib14internalGlobalAA13InternalClassCvau"
// IMPLEMENTATION-DAG: "_$e3Lib14internalGlobal_Wz"
// IMPLEMENTATION-DAG: "_$e3Lib14internalGlobal_WZ"
var internalGlobal = InternalClass()

// INTERFACE-DAG: "_$e3Lib6helperyS2iF"
func helper(_ x: Int) -> Int { x &* 3 }

// A generic function is emitted into each client that uses it, so it refers
// to the internal declarations above.
public func generic<T: P>(_ t: T) -> Int {
  helper(t.f()) &+ internalGlobal.get()
}

// INTERFACE-DAG: "_$e3Lib5makePAA1P_pyF"
public func makeP() -> any P { Internal(x: 2) }
