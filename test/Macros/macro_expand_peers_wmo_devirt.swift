// REQUIRES: swift_swift_parser, executable_test

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// RUN: %host-build-swift -swift-version 5 -emit-library -o %t/%target-library-name(MacroDefinition) -module-name=MacroDefinition %t/macros.swift -g -no-toolchain-stdlib-rpath
// RUN: %target-swift-frontend -swift-version 5 -O -whole-module-optimization -emit-sil -module-name main %t/main.swift -load-plugin-library %t/%target-library-name(MacroDefinition) | %FileCheck %s --check-prefix=CHECK-SIL
// RUN: %target-build-swift -swift-version 5 -O -whole-module-optimization -load-plugin-library %t/%target-library-name(MacroDefinition) %t/main.swift -o %t/main
// RUN: %target-codesign %t/main
// RUN: %target-run %t/main | %FileCheck %s --check-prefix=CHECK-EXEC

//--- macros.swift
import SwiftSyntax
import SwiftSyntaxMacros

public struct MakeProxyMacro: PeerMacro {
  public static func expansion(
    of node: AttributeSyntax,
    providingPeersOf declaration: some DeclSyntaxProtocol,
    in context: some MacroExpansionContext
  ) throws -> [DeclSyntax] {
    return [
      """
      enum ServiceAssembly {
        final class _Proxy: Service {
          let base: any Service
          init(base: any Service) { self.base = base }
          func run(_ input: String) -> String {
            "proxied:" + base.run(input)
          }
        }
        static func make(_ base: any Service) -> any Service {
          _Proxy(base: base)
        }
      }
      """
    ]
  }
}

//--- main.swift
@attached(peer, names: named(ServiceAssembly))
macro MakeProxy() = #externalMacro(module: "MacroDefinition", type: "MakeProxyMacro")

@MakeProxy
protocol Service {
  func run(_ input: String) -> String
}

final class RealService: Service {
  let tag: String
  init(tag: String) { self.tag = tag }
  func run(_ input: String) -> String {
    "\(tag):\(input)"
  }
}

// CHECK-SIL-LABEL: sil hidden [noinline] @$s4main6invokeySSAA7Service_pF :
// CHECK-SIL-NOT: unchecked_addr_cast
// CHECK-SIL: witness_method $@opened({{.*}}, any Service) Self, #Service.run
// CHECK-SIL: } // end sil function '$s4main6invokeySSAA7Service_pF'
@inline(never)
func invoke(_ service: any Service) -> String {
  service.run("hello")
}

let service: any Service = ServiceAssembly.make(RealService(tag: "real"))
// CHECK-EXEC: proxied:real:hello
print(invoke(service))
