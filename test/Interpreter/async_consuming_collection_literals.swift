// RUN: %target-run-simple-swift(-enable-experimental-feature CollectionLiteralsWithOwnership -parse-as-library) | %FileCheck %s
// RUN: %target-run-simple-swift(-enable-experimental-feature CollectionLiteralsWithOwnership -parse-as-library -O -Xfrontend -sil-verify-all) | %FileCheck %s

// REQUIRES: executable_test
// REQUIRES: concurrency
// REQUIRES: swift_feature_CollectionLiteralsWithOwnership
// UNSUPPORTED: use_os_stdlib
// UNSUPPORTED: back_deployment_runtime
// UNSUPPORTED: back_deploy_concurrency
// UNSUPPORTED: freestanding

// Collection literals with 'async' elements use the 'async' consuming
// initializers of ExpressibleByAsyncConsumingArrayLiteral and
// ExpressibleByAsyncConsumingDictionaryLiteral. The elements are evaluated in
// the isolation of the enclosing code.

final class Tracked {
  let tag: String
  init(_ tag: String) { self.tag = tag }
  deinit { print("Tracked(\(tag)) deinit") }
}

struct NC: ~Copyable {
  let value: Int
  deinit { print("NC(\(value)) deinit") }
}

struct MyErr: Error {}

func value<T>(_ x: T) async -> T {
  await Task.yield()
  return x
}

func make(_ tag: String, failing: Bool = false) async throws(MyErr) -> Tracked {
  await Task.yield()
  print("evaluating \(tag)")
  if failing { throw MyErr() }
  return Tracked(tag)
}

func makeNC(_ v: Int) async -> NC {
  await Task.yield()
  return NC(value: v)
}

@available(SwiftStdlib 6.6, *)
func generic<T: ExpressibleByAsyncConsumingArrayLiteral & ~Copyable>(
  _: T.Type
) async -> T where T.ArrayLiteralElement == Int {
  await [await value(1), 2, await value(3)]
}

// An option set gets its 'async' initializer from the SetAlgebra default.
struct Flags: OptionSet {
  let rawValue: Int
  static let a = Flags(rawValue: 1)
  static let b = Flags(rawValue: 2)
  static let c = Flags(rawValue: 4)
}

@available(SwiftStdlib 6.6, *)
extension Flags: ExpressibleByAsyncConsumingArrayLiteral {}

@MainActor var mainActorCounter = 0

@MainActor func onMainActor(_ x: Int) -> Int {
  MainActor.preconditionIsolated()
  mainActorCounter += 1
  return x
}

@available(SwiftStdlib 6.6, *)
@MainActor func mainActorLiteral() async -> Set<Int> {
  // The elements are evaluated on the main actor, without 'await' for the
  // synchronous main-actor-isolated calls.
  await [onMainActor(1), await value(2), onMainActor(3)]
}

@available(SwiftStdlib 6.6, *)
actor Counter {
  var count = 0

  func next() -> Int {
    count += 1
    return count
  }

  func literal() async -> UniqueArray<Int> {
    // 'next()' is isolated to this actor, so it doesn't need 'await'.
    await [next(), await value(10), next()]
  }
}

@main
struct Main {
  static func main() async {
    guard #available(SwiftStdlib 6.6, *) else { fatalError() }

    // CHECK: set: [1, 2, 3]
    let s: Set<Int> = await [await value(1), 2, await value(3)]
    print("set:", s.sorted())

    // CHECK-NEXT: unique: 2 1 2
    let u: UniqueArray<NC> = await [await makeNC(1), NC(value: 2)]
    print("unique:", u.count, u[0].value, u[1].value)

    // CHECK-NEXT: dictionary: [(1, "one"), (2, "two")]
    let d: [Int: String] = await [await value(1): "one", 2: await value("two")]
    print("dictionary:", d.sorted { $0.key < $1.key }.map { ($0.key, $0.value) })

    // CHECK-NEXT: simd: SIMD4<Float>(1.0, 2.0, 3.0, 4.0)
    let v: SIMD4<Float> = await [1, await value(2), 3, await value(4)]
    print("simd:", v)

    // CHECK-NEXT: generic set: [1, 2, 3]
    print("generic set:", await generic(Set<Int>.self).sorted())

    // CHECK-NEXT: option set: 5
    let f: Flags = await [await value(.a), .c, await value(.a)]
    print("option set:", f.rawValue)

    // CHECK-NEXT: generic inline array: 1 2 3
    let ia = await generic(InlineArray<3, Int>.self)
    print("generic inline array:", ia[0], ia[1], ia[2])

    // CHECK-NEXT: main actor: [1, 2, 3] 2
    let m = await mainActorLiteral()
    print("main actor:", m.sorted(), mainActorCounter)

    // CHECK-NEXT: actor: [1, 10, 2]
    let counter = Counter()
    let a = await counter.literal()
    print("actor:", [a[0], a[1], a[2]])

    // An error partway through destroys the elements appended so far.
    // CHECK-NEXT: evaluating a
    // CHECK-NEXT: evaluating b
    // CHECK-NEXT: Tracked(a) deinit
    // CHECK-NEXT: caught MyErr
    do throws(MyErr) {
      let t: UniqueArray<Tracked> =
        await [try await make("a"), try await make("b", failing: true),
                   try await make("never")]
      print("unexpected", t.count)
    } catch {
      print("caught MyErr")
    }

    // CHECK-NEXT: NC(1) deinit
    // CHECK-NEXT: NC(2) deinit
    _ = consume u
  }
}
