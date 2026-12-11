// RUN: %target-run-simple-swift(-target %target-swift-6.0-abi-triple) | %FileCheck %s
// REQUIRES: executable_test
// UNSUPPORTED: use_os_stdlib
// UNSUPPORTED: back_deployment_runtime

// A typed-throws closure literal passed as a value of a generic parameter
// type `T` is emitted at the maximally abstract pattern, which throws its
// error indirectly.

struct PayloadError: Error {
  let code: Int
  let message: String
}

struct SmallError: Error {
  let code: Int
}

func call<T>(_ x: T) -> String {
  if let f = x as? () throws(PayloadError) -> Int {
    do { return "ok \(try f())" } catch { return "typed \(error.code) \(error.message)" }
  }
  if let f = x as? () throws -> Int {
    do { return "ok \(try f())" } catch { return "untyped \(error)" }
  }
  return "no cast"
}

func work(_ fail: Bool) throws(PayloadError) -> Int {
  if fail { throw PayloadError(code: 3, message: "three") }
  return 5
}

func callGeneric<E: Error>(_ e: E) -> String {
  call({ () throws(E) -> Int in throw e })
}

// CHECK: typed 1 one
print(call({ () throws(PayloadError) -> Int in
  throw PayloadError(code: 1, message: "one")
}))

// CHECK-NEXT: typed 3 three
print(call({ () throws(PayloadError) -> Int in try work(true) }))

// CHECK-NEXT: ok 5
print(call({ () throws(PayloadError) -> Int in try work(false) }))

// CHECK-NEXT: typed 13 rethrown
print(call({ () throws(PayloadError) -> Int in
  do throws(PayloadError) {
    return try work(true)
  } catch {
    throw PayloadError(code: error.code + 10, message: "rethrown")
  }
}))

// CHECK-NEXT: untyped SmallError(code: 2)
print(call({ () throws -> Int in throw SmallError(code: 2) }))

// CHECK-NEXT: typed 7 generic
print(callGeneric(PayloadError(code: 7, message: "generic")))
