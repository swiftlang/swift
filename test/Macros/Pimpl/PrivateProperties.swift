// REQUIRES: swift_swift_parser
// REQUIRES: swift_feature_PimplMacro
// REQUIRES: executable_test

// DEFINE: %{pimpl} = -plugin-path %swift-plugin-dir -enable-experimental-feature PimplMacro
// RUN: %empty-directory(%t)
// RUN: split-file %s %t
// RUN: %target-swift-frontend %t/owners.swift %t/errors.swift %{pimpl} -typecheck \
// RUN:   -strict-memory-safety -verify
// RUN: env SWIFT_BACKTRACE="" %target-swift-frontend %t/owners.swift %{pimpl} -typecheck \
// RUN:   -dump-macro-expansions 2>&1 | %FileCheck %s --check-prefix=EXPANSION
// RUN: %target-build-swift %t/owners.swift %t/main.swift %{pimpl} -o %t/a.out
// RUN: %target-codesign %t/a.out
// RUN: %target-run %t/a.out | %FileCheck %s
// RUN: %target-build-swift %t/owners.swift %t/main.swift %{pimpl} -O -o %t/a-opt.out
// RUN: %target-codesign %t/a-opt.out
// RUN: %target-run %t/a-opt.out | %FileCheck %s

// As for a memberwise initializer (SE-0502), a private property with an
// initial value, or of optional type, isn't an `allocatePimpl` parameter, and
// any other private property makes `allocatePimpl` as narrow as itself.

// EXPANSION-LABEL: init(name: consuming String, hits: consuming Int, secret: consuming Secret, last: consuming String?) {
// EXPANSION: @unsafe static func allocatePimpl(name: consuming String) -> UnsafeMutableRawPointer {
// EXPANSION-NEXT: unsafe UnsafeMutableRawPointer(Unmanaged.passRetained(PimplStorage(name: name, hits: 0, secret: Secret(), last: nil)).toOpaque())
// EXPANSION: return unsafe UnsafeMutableRawPointer(Unmanaged.passRetained(PimplStorage(name: _pimplCopy(source.name), hits: _pimplCopy(source.hits), secret: _pimplCopy(source.secret), last: _pimplCopy(source.last))).toOpaque())

// EXPANSION-LABEL: init(token: consuming Token) {
// EXPANSION: @unsafe private static func allocatePimpl(token: consuming Token) -> UnsafeMutableRawPointer {
// EXPANSION: @unsafe nonisolated static func destroyPimpl(_ pointer: UnsafeMutableRawPointer?) {

// EXPANSION-LABEL: init(secret: consuming Secret) {
// EXPANSION: @unsafe fileprivate static func allocatePimpl(secret: consuming Secret) -> UnsafeMutableRawPointer {

// EXPANSION-LABEL: init(count: consuming Int) {
// EXPANSION: @unsafe static func allocatePimpl(count: consuming Int = 0) -> UnsafeMutableRawPointer {

// CHECK: cache: 11 22, last c
// CHECK-NEXT: copy: 33
// CHECK-NEXT: narrowed: 6
// CHECK-NEXT: file-private: 5
// CHECK-NEXT: counted: 4

//--- owners.swift
private struct Secret { var value = 0 }

/// `allocatePimpl` stays internal, and a copy keeps the private values.
@safe final class Cache {
  var pImpl: UnsafeMutableRawPointer?
  init() {}
  deinit { unsafe Self.destroyPimpl(pImpl) }
}

@Pimpl(copyable: true)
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

/// `allocatePimpl` is private, and takes a type private to the extension.
@safe final class Narrowed {
  var pImpl: UnsafeMutableRawPointer?
  init(token: Int) { unsafe pImpl = Self.allocatePimpl(token: Token(value: token)) }
  deinit { unsafe Self.destroyPimpl(pImpl) }
}

@Pimpl
extension Narrowed {
  private struct Token { var value: Int }
  private var token: Token
  var doubled: Int { token.value * 2 }
}

/// `allocatePimpl` is fileprivate.
@safe final class FilePrivate {
  var pImpl: UnsafeMutableRawPointer?
  init() {}
  deinit { unsafe Self.destroyPimpl(pImpl) }
}

@Pimpl
extension FilePrivate {
  fileprivate var secret: Secret
  var value: Int { secret.value }
}

func makeFilePrivate() -> FilePrivate {
  let owner = FilePrivate()
  unsafe owner.pImpl = FilePrivate.allocatePimpl(secret: Secret(value: 5))
  return owner
}

/// `private(set)` doesn't count.
@safe final class Counted {
  var pImpl: UnsafeMutableRawPointer?
  init() {}
  deinit { unsafe Self.destroyPimpl(pImpl) }
}

@Pimpl
extension Counted {
  private(set) var count: Int = 0
}

//--- errors.swift
func misuse() {
  _ = unsafe Cache.allocatePimpl(name: "c", hits: 1) // expected-error {{extra argument 'hits' in call}}
  unsafe Narrowed.destroyPimpl(nil)
  let counted = Counted()
  unsafe counted.pImpl = Counted.allocatePimpl(count: 1)
  counted.count = 2 // expected-error {{cannot assign to property: 'count' setter is inaccessible}}
}

//--- main.swift
let cache = Cache()
cache.pImpl = Cache.allocatePimpl(name: "c")
print("cache: \(cache.hit()) \(cache.hit()), last \(cache.lastName ?? "-")")
let copy = Cache()
copy.pImpl = Cache.copyPimpl(cache.pImpl)
print("copy: \(copy.hit())")
print("narrowed: \(Narrowed(token: 3).doubled)")
print("file-private: \(makeFilePrivate().value)")
let counted = Counted()
counted.pImpl = Counted.allocatePimpl(count: 4)
print("counted: \(counted.count)")
