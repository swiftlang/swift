// REQUIRES: swift_swift_parser
// REQUIRES: swift_feature_PimplMacro

// DEFINE: %{pimpl} = -plugin-path %swift-plugin-dir -enable-experimental-feature PimplMacro
// RUN: %empty-directory(%t)
// RUN: split-file %s %t
// RUN: %target-swift-frontend %t/Lib.swift %{pimpl} -emit-module -module-name Lib \
// RUN:   -package-name Package -enable-library-evolution -strict-memory-safety -verify \
// RUN:   -emit-module-interface-path %t/Lib.swiftinterface \
// RUN:   -emit-package-module-interface-path %t/Lib.package.swiftinterface -o %t/Lib.swiftmodule
// RUN: %FileCheck %s --implicit-check-not=Pimpl < %t/Lib.swiftinterface
// RUN: %FileCheck %s --check-prefixes=CHECK,PACKAGE --implicit-check-not=Pimpl \
// RUN:   < %t/Lib.package.swiftinterface
// RUN: %target-swift-frontend %t/client.swift %{pimpl} -typecheck -I %t -package-name Package \
// RUN:   -verify -verify-ignore-unrelated
// RUN: env SWIFT_BACKTRACE="" %target-swift-frontend %t/Lib.swift %{pimpl} -typecheck \
// RUN:   -module-name Lib -package-name Package -dump-macro-expansions 2>&1 \
// RUN:   | %FileCheck %s --check-prefix=EXPANSION

// In a `public` or `package` extension the generated functions are
// `internal`, so other modules can't create or free the storage. The
// properties keep the access they're declared with.

// Every generated function, in both extensions, is `internal`.
// EXPANSION-NOT: {{^}}@unsafe static func
// EXPANSION-NOT: {{^}}func
// EXPANSION:     @unsafe internal static func allocatePimpl(count: consuming Int = 0) -> UnsafeMutableRawPointer {
// EXPANSION:     @unsafe internal nonisolated static func destroyPimpl(_ pointer: UnsafeMutableRawPointer?) {
// EXPANSION-NOT: {{^}}@unsafe static func
// EXPANSION-NOT: {{^}}func
// EXPANSION:     @unsafe internal static func allocatePimpl(count: consuming Int = 0) -> UnsafeMutableRawPointer {
// EXPANSION:     @unsafe internal nonisolated static func destroyPimpl(_ pointer: UnsafeMutableRawPointer?) {
// EXPANSION-NOT: {{^}}@unsafe static func
// EXPANSION-NOT: {{^}}func

// The interface records the flag, but has no `@Pimpl` to need it.
// CHECK:      // swift-module-flags: {{.*}} -enable-experimental-feature PimplMacro
// CHECK:      final public class PublicOwner {
// CHECK-NEXT:   public init()
// CHECK:      extension Lib{{::|\.}}PublicOwner {
// CHECK-NEXT:   final public var count: Swift{{::|\.}}Int {
// CHECK-NEXT:     _read
// CHECK-NEXT:     _modify
// CHECK-NEXT:   }
// CHECK-NEXT: }

// PACKAGE:      final package class PackageOwner {
// PACKAGE-NEXT:   package init()
// PACKAGE:      extension Lib{{::|\.}}PackageOwner {
// PACKAGE-NEXT:   final package var count: Swift{{::|\.}}Int {
// PACKAGE-NEXT:     _read
// PACKAGE-NEXT:     _modify
// PACKAGE-NEXT:   }
// PACKAGE-NEXT: }

//--- Lib.swift
@safe public final class PublicOwner {
  var pImpl: UnsafeMutableRawPointer?
  public init() { unsafe pImpl = Self.allocatePimpl() }
  deinit { unsafe Self.destroyPimpl(pImpl) }
}

@Pimpl
public extension PublicOwner {
  var count: Int = 0
}

@safe package final class PackageOwner {
  var pImpl: UnsafeMutableRawPointer?
  package init() { unsafe pImpl = Self.allocatePimpl() }
  deinit { unsafe Self.destroyPimpl(pImpl) }
}

@Pimpl
package extension PackageOwner {
  var count: Int = 0
}

//--- client.swift
import Lib

func use(_ owner: PublicOwner, _ packageOwner: PackageOwner) {
  owner.count += 1
  packageOwner.count += 1

  _ = PublicOwner.allocatePimpl() // expected-error {{'allocatePimpl' is inaccessible due to 'internal' protection level}}
  PublicOwner.destroyPimpl(nil) // expected-error {{'destroyPimpl' is inaccessible due to 'internal' protection level}}
  _ = PackageOwner.allocatePimpl() // expected-error {{'allocatePimpl' is inaccessible due to 'internal' protection level}}
  PackageOwner.destroyPimpl(nil) // expected-error {{'destroyPimpl' is inaccessible due to 'internal' protection level}}
}
