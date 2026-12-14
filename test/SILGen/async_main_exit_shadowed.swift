// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// The mock SDK's Darwin module lacks exit(), so SILGen searches all loaded
// modules for one. Swift functions named exit must not be chosen.

// RUN: %target-swift-frontend(mock-sdk: %clang-importer-sdk) -emit-module %t/Lib.swift -module-name Lib -o %t/Lib.swiftmodule
// RUN: %target-swift-emit-silgen-ossa(mock-sdk: %clang-importer-sdk) -o /dev/null -enable-sil-opaque-values -parse-as-library -I %t %t/ImportsExit.swift -module-name ImportsExit
// RUN: %target-swift-emit-sil(mock-sdk: %clang-importer-sdk) -sil-verify-all -o /dev/null -enable-sil-opaque-values -parse-as-library -I %t %t/ImportsExit.swift -module-name ImportsExit
// RUN: %target-swift-emit-silgen(mock-sdk: %clang-importer-sdk) -parse-as-library -I %t %t/ImportsExit.swift -module-name ImportsExit | %FileCheck %s --implicit-check-not=4exitys5NeverOs5Int32VFTo
// RUN: %target-swift-emit-silgen(mock-sdk: %clang-importer-sdk) -parse-as-library %t/DeclaresExit.swift -module-name DeclaresExit | %FileCheck %s --implicit-check-not=4exitys5NeverOs5Int32VFTo
// RUN: %target-swift-emit-silgen(mock-sdk: %clang-importer-sdk) %t/main.swift -module-name TopLevel | %FileCheck %s --implicit-check-not=4exitys5NeverOs5Int32VFTo

// REQUIRES: concurrency
// REQUIRES: objc_interop

// CHECK: function_ref @[[EXIT:\$s[0-9A-Za-z]+4exitys5NeverOs5Int32VFTo]] : $@convention(c) (Int32) -> Never
// CHECK: sil hidden_external [asmname "exit"] @[[EXIT]] : $@convention(c) (Int32) -> Never

//--- Lib.swift
public func exit(_ code: Int32) -> Never { fatalError() }

//--- ImportsExit.swift
import Lib

@main struct Main {
  static func main() async {}
}

//--- DeclaresExit.swift
func exit(_ code: Int32) -> Never { fatalError() }

@main struct Main {
  static func main() async {}
}

//--- main.swift
func exit(_ code: Int32) -> Never { fatalError() }

func f() async {}
await f()
