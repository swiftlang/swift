// RUN: %empty-directory(%t)
// RUN: %target-swift-frontend -enable-experimental-feature Embedded -parse-as-library %s -c -o %t/a.o
// RUN: %target-embedded-link %target-clang-resource-dir-opt %t/a.o -o %t/a.out -L%swift_obj_root/lib/swift/embedded/%module-target-triple %target-clang-resource-dir-opt -lswift_Concurrency %target-swift-default-executor-opt %target-embedded-concurrency-threading-shim -dead_strip
// RUN: %target-run %t/a.out | %FileCheck %s

// REQUIRES: executable_test
// REQUIRES: optimized_stdlib
// REQUIRES: OS=macosx || OS=wasip1
// REQUIRES: swift_feature_Embedded

import _Concurrency

struct CodeError: Error {
  var code: Int
}

struct EmptyError: Error {}

func resumeBeforeAwait() async {
  do throws(CodeError) {
    _ = try await withContinuation(of: Int.self, throwing: CodeError.self) {
      (continuation: consuming Continuation<Int, CodeError>,
       waiter: consuming ContinuationWaiter<Int, CodeError>)
      async throws(CodeError) -> Int in
      continuation.resume(throwing: CodeError(code: 1))
      return try await waiter.wait()
    }
  } catch {
    print("before await: \(error.code)")
  }
}

func resumeBoxed() async {
  do throws(CodeError) {
    _ = try await withContinuation(of: Int.self, throwing: CodeError.self) {
      (continuation: consuming Continuation<Int, CodeError>,
       waiter: consuming ContinuationWaiter<Int, CodeError>)
      async throws(CodeError) -> Int in
      UnsafeContinuation(continuation).resume(throwing: CodeError(code: 2))
      return try await waiter.wait()
    }
  } catch {
    print("boxed: \(error.code)")
  }
}

func resumeAnyError() async {
  do {
    _ = try await withContinuation(of: Int.self, throwing: (any Error).self) {
      (continuation: consuming Continuation<Int, any Error>,
       waiter: consuming ContinuationWaiter<Int, any Error>) in
      continuation.resume(throwing: CodeError(code: 3))
      return try await waiter.wait()
    }
  } catch let error as CodeError {
    print("any Error: \(error.code)")
  } catch {
    print("any Error: wrong type")
  }
}

func resumeEmptyError() async {
  do throws(EmptyError) {
    _ = try await withContinuation(of: Int.self, throwing: EmptyError.self) {
      (continuation: consuming Continuation<Int, EmptyError>,
       waiter: consuming ContinuationWaiter<Int, EmptyError>)
      async throws(EmptyError) -> Int in
      continuation.resume(throwing: EmptyError())
      return try await waiter.wait()
    }
    print("empty: returned")
  } catch {
    print("empty: thrown")
  }
}

func resumeNormalContinuation() async {
  do throws(CodeError) {
    _ = try await withContinuation(of: Int.self, throwing: CodeError.self) {
      (continuation: consuming Continuation<Int, CodeError>) in
      continuation.resume(throwing: CodeError(code: 4))
    }
  } catch {
    print("normal: \(error.code)")
  }
}

@main
struct Main {
  static func main() async {
    await resumeBeforeAwait()
    await resumeBoxed()
    await resumeAnyError()
    await resumeEmptyError()
    await resumeNormalContinuation()

    // CHECK: before await: 1
    // CHECK: boxed: 2
    // CHECK: any Error: 3
    // CHECK: empty: thrown
    // CHECK: normal: 4
  }
}
