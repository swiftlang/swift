// REQUIRES: executable_test
// REQUIRES: swift_swift_parser

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// RUN: %target-swift-frontend -typecheck -verify -strict-memory-safety -plugin-path %swift-plugin-dir \
// RUN:   %t/owners.swift %t/errors.swift
// RUN: env SWIFT_BACKTRACE="" %target-swift-frontend %t/owners.swift -typecheck -plugin-path %swift-plugin-dir \
// RUN:   -dump-macro-expansions 2>&1 | %FileCheck %s --check-prefix=EXPANSION
// RUN: %target-build-swift -plugin-path %swift-plugin-dir %t/owners.swift %t/main.swift -o %t/a.out
// RUN: %target-codesign %t/a.out
// RUN: %target-run %t/a.out | %FileCheck %s
// RUN: %target-build-swift -O -plugin-path %swift-plugin-dir %t/owners.swift %t/main.swift -o %t/a-opt.out
// RUN: %target-codesign %t/a-opt.out
// RUN: %target-run %t/a-opt.out | %FileCheck %s

// As for a memberwise initializer (SE-0502), a private property with an
// initial value, or of optional type, isn't an `initPimpl` parameter, and any
// other private property makes `initPimpl` and `allocatePimpl` as narrow as
// itself.

// EXPANSION-LABEL: init(name: consuming String, hits: consuming Int, secret: consuming Secret, last: consuming String?) {
// EXPANSION: @unsafe static func allocatePimpl(name: consuming String) -> UnsafeMutableRawPointer {
// EXPANSION-NEXT: unsafe UnsafeMutableRawPointer(Unmanaged.passRetained(PimplStorage(name: name, hits: 0, secret: Secret(), last: nil)).toOpaque())
// EXPANSION: {{^}}func initPimpl(name: consuming String) {

// EXPANSION-LABEL: init(token: consuming Token) {
// EXPANSION: @unsafe private static func allocatePimpl(token: consuming Token) -> UnsafeMutableRawPointer {
// EXPANSION: @unsafe nonisolated static func destroyPimpl(_ pointer: UnsafeMutableRawPointer?) {
// EXPANSION: {{^}}private func initPimpl(token: consuming Token) {
// EXPANSION: {{^}}func deinitPimpl() {

// EXPANSION-LABEL: init(secret: consuming Secret) {
// EXPANSION: @unsafe fileprivate static func allocatePimpl(secret: consuming Secret) -> UnsafeMutableRawPointer {
// EXPANSION: {{^}}fileprivate func initPimpl(secret: consuming Secret) {

// EXPANSION-LABEL: init(count: consuming Int) {
// EXPANSION: @unsafe static func allocatePimpl(count: consuming Int = 0) -> UnsafeMutableRawPointer {
// EXPANSION: {{^}}func initPimpl(count: consuming Int = 0) {

// CHECK: cache: 11 22, last c
// CHECK-NEXT: narrowed: 6
// CHECK-NEXT: file-private: 5
// CHECK-NEXT: counted: 4

//--- owners.swift
private struct Secret { var value = 0 }

/// `initPimpl` stays internal.
@safe final class Cache {
  var pImpl: UnsafeMutableRawPointer?
  init() {}
  deinit { deinitPimpl() }
}

@Pimpl
extension Cache {
  var name: String
  private var hits: Int = 0
  fileprivate var secret: Secret = Secret()
  private var last: String?

  func hit() -> Int {
    hits += 1
    secret.value += 10
    last = name
    return hits + secret.value
  }
  var lastName: String? { last }
}

/// `initPimpl` is private, and takes a type private to the extension.
@safe final class Narrowed {
  var pImpl: UnsafeMutableRawPointer?
  init(token: Int) { initPimpl(token: Token(value: token)) }
  deinit { deinitPimpl() }
}

@Pimpl
extension Narrowed {
  private struct Token { var value: Int }
  private var token: Token
  var doubled: Int { token.value * 2 }
}

/// `initPimpl` is fileprivate.
@safe final class FilePrivate {
  var pImpl: UnsafeMutableRawPointer?
  init() {}
  deinit { deinitPimpl() }
}

@Pimpl
extension FilePrivate {
  fileprivate var secret: Secret
  var value: Int { secret.value }
}

func makeFilePrivate() -> FilePrivate {
  let owner = FilePrivate()
  owner.initPimpl(secret: Secret(value: 5))
  return owner
}

/// `private(set)` doesn't count.
@safe final class Counted {
  var pImpl: UnsafeMutableRawPointer?
  init() {}
  deinit { deinitPimpl() }
}

@Pimpl
extension Counted {
  private(set) var count: Int = 0
}

//--- errors.swift
func misuse(_ cache: Cache, _ narrowed: Narrowed) {
  cache.initPimpl(name: "c", hits: 1) // expected-error {{extra argument 'hits' in call}}
  unsafe Narrowed.destroyPimpl(nil)
  narrowed.deinitPimpl()
  let counted = Counted()
  counted.initPimpl(count: 1)
  counted.count = 2 // expected-error {{cannot assign to property: 'count' setter is inaccessible}}
}

//--- main.swift
let cache = Cache()
cache.initPimpl(name: "c")
print("cache: \(cache.hit()) \(cache.hit()), last \(cache.lastName ?? "-")")
print("narrowed: \(Narrowed(token: 3).doubled)")
print("file-private: \(makeFilePrivate().value)")
let counted = Counted()
counted.initPimpl(count: 4)
print("counted: \(counted.count)")
