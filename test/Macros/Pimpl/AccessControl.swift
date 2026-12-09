// REQUIRES: swift_swift_parser

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// In a `public` or `package` extension the generated functions are
// `internal`, so other modules can't create or free the storage. The
// properties keep the access they're declared with.

// RUN: %target-swift-frontend -emit-module %t/Lib.swift -module-name Lib -package-name Package \
// RUN:   -enable-library-evolution -emit-module-interface-path %t/Lib.swiftinterface \
// RUN:   -emit-package-module-interface-path %t/Lib.package.swiftinterface \
// RUN:   -o %t/Lib.swiftmodule -plugin-path %swift-plugin-dir -strict-memory-safety -verify
// RUN: %FileCheck %s --implicit-check-not=Pimpl < %t/Lib.swiftinterface
// RUN: %FileCheck %s --check-prefixes=CHECK,PACKAGE --implicit-check-not=Pimpl < %t/Lib.package.swiftinterface
// RUN: %target-swift-frontend -typecheck -verify -verify-ignore-unrelated -I %t %t/client.swift -package-name Package -plugin-path %swift-plugin-dir

// RUN: env SWIFT_BACKTRACE="" %target-swift-frontend %t/Lib.swift -typecheck -module-name Lib -package-name Package \
// RUN:   -plugin-path %swift-plugin-dir -dump-macro-expansions 2>&1 | %FileCheck %s --check-prefix=EXPANSION

// Every generated function, in both extensions, is `internal`.
// EXPANSION-NOT: {{^}}@unsafe static func
// EXPANSION-NOT: {{^}}func
// EXPANSION:     @unsafe internal static func allocatePimpl(count: consuming Int = 0) -> UnsafeMutableRawPointer {
// EXPANSION:     @unsafe internal nonisolated static func destroyPimpl(_ pointer: UnsafeMutableRawPointer?) {
// EXPANSION:     internal func initPimpl(count: consuming Int = 0) {
// EXPANSION:     internal func deinitPimpl() {
// EXPANSION-NOT: {{^}}@unsafe static func
// EXPANSION-NOT: {{^}}func
// EXPANSION:     @unsafe internal static func allocatePimpl(count: consuming Int = 0) -> UnsafeMutableRawPointer {
// EXPANSION:     @unsafe internal nonisolated static func destroyPimpl(_ pointer: UnsafeMutableRawPointer?) {
// EXPANSION:     internal func initPimpl(count: consuming Int = 0) {
// EXPANSION:     internal func deinitPimpl() {
// EXPANSION-NOT: {{^}}@unsafe static func
// EXPANSION-NOT: {{^}}func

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
  public init() { initPimpl() }
  deinit { deinitPimpl() }
}

@Pimpl
public extension PublicOwner {
  var count: Int = 0
}

@safe package final class PackageOwner {
  var pImpl: UnsafeMutableRawPointer?
  package init() { initPimpl() }
  deinit { deinitPimpl() }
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

  owner.initPimpl() // expected-error {{'initPimpl' is inaccessible due to 'internal' protection level}}
  owner.deinitPimpl() // expected-error {{'deinitPimpl' is inaccessible due to 'internal' protection level}}
  _ = PublicOwner.allocatePimpl() // expected-error {{'allocatePimpl' is inaccessible due to 'internal' protection level}}
  PublicOwner.destroyPimpl(nil) // expected-error {{'destroyPimpl' is inaccessible due to 'internal' protection level}}
  packageOwner.initPimpl() // expected-error {{'initPimpl' is inaccessible due to 'internal' protection level}}
  PackageOwner.destroyPimpl(nil) // expected-error {{'destroyPimpl' is inaccessible due to 'internal' protection level}}
}
