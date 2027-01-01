// RUN: %target-run-simple-swift(-enable-experimental-feature CollectionLiteralsWithOwnership -enable-experimental-feature OnceFunctions -parse-as-library) | %FileCheck %s
// RUN: %target-run-simple-swift(-enable-experimental-feature CollectionLiteralsWithOwnership -enable-experimental-feature OnceFunctions -parse-as-library -O -Xfrontend -sil-verify-all) | %FileCheck %s

// REQUIRES: executable_test
// REQUIRES: concurrency
// REQUIRES: swift_feature_CollectionLiteralsWithOwnership
// REQUIRES: swift_feature_OnceFunctions
// UNSUPPORTED: use_os_stdlib
// UNSUPPORTED: back_deployment_runtime

// Dictionary literals of types that conform to
// ExpressibleByConsumingDictionaryLiteral pass the keys and values, one pair
// at a time, to the 'append' function given to the initializer's
// exactly-once closure, which evaluates them in order.

struct NC: ~Copyable {
  let tag: String
  init(_ tag: String) { self.tag = tag }
  deinit { print("NC(\(tag)) deinit") }
}

struct MyErr: Error {}

final class Tracked {
  let tag: String
  init(_ tag: String) { self.tag = tag }
  deinit { print("Tracked(\(tag)) deinit") }
}

func make(_ tag: String, failing: Bool = false) throws(MyErr) -> Tracked {
  print("evaluating \(tag)")
  if failing { throw MyErr() }
  return Tracked(tag)
}

func key(_ tag: String) -> String {
  print("evaluating key \(tag)")
  return tag
}

func untypedMake(_ n: Int) throws -> Int { n }
func asyncInt(_ n: Int) async -> Int { n }

/// Records the key-value pairs it's initialized with, which can be
/// noncopyable.
@available(SwiftStdlib 6.6, *)
struct Pairs<Key: ~Copyable, Value: ~Copyable>: ~Copyable,
    ExpressibleByConsumingDictionaryLiteral {
  var keys: UniqueArray<Key>
  var values: UniqueArray<Value>

  init<E: Error>(
    dictionaryLiteralCapacity capacity: Int,
    initializingByAppendingWith initializer: @once (
      _ append: (consuming Key, consuming Value) -> Void
    ) throws(E) -> Void
  ) throws(E) {
    print("capacity: \(capacity)")
    keys = UniqueArray(capacity: capacity)
    values = UniqueArray(capacity: capacity)
    try initializer { key, value in
      keys.append(key)
      values.append(value)
    }
  }
}

@available(SwiftStdlib 6.6, *)
func ints() {
  let p: Pairs<String, Int> = ["a": 1, "b": 2, "c": 3]
  print("ints:", p.keys.count, p.keys[0], p.values[0], p.keys[2], p.values[2])
}

// The exactly-once closure can consume noncopyable values that it captures.
@available(SwiftStdlib 6.6, *)
func noncopyableLocals() {
  let k = NC("let k")
  var v = NC("var v")
  v = NC("var v2")
  let p: Pairs<NC, NC> = [k: v, NC("temp key"): NC("temp value")]
  print("noncopyable:", p.keys.count, p.keys[0].tag, p.values[0].tag,
        p.keys[1].tag, p.values[1].tag)
}

// An error thrown partway through stops evaluating the keys and values, and
// those that were already appended are destroyed exactly once.
@available(SwiftStdlib 6.6, *)
func throwingPartway() {
  do throws(MyErr) {
    let p: Pairs<String, Tracked> =
      [key("first"): try make("first"),
       key("second"): try make("second", failing: true),
       key("never"): try make("never")]
    print("unexpected", p.keys.count)
  } catch {
    print("caught MyErr")
  }
}

@available(SwiftStdlib 6.6, *)
func throwingUntyped() throws -> Int {
  let p: Pairs<String, Int> = ["a": try untypedMake(1), "b": 2]
  return p.keys.count
}

@available(SwiftStdlib 6.6, *)
func closureInElement() {
  let base = 10
  let p: Pairs<String, Int> = [{ "x\(base)" }(): { base + 1 }()]
  print("closures:", p.keys[0], p.values[0])
}

@available(SwiftStdlib 6.6, *)
func generic<T: ExpressibleByConsumingDictionaryLiteral & ~Copyable>(
  _: T.Type
) -> T where T.Key == String, T.Value == Int {
  ["seven": 7, "eight": 8]
}

@available(SwiftStdlib 6.6, *)
func dictionaryLiteral() {
  let d: [String: Int] = ["one": 1, "two": 2, "three": 3]
  print("dictionary:", d.count, d["one"]!, d["two"]!, d["three"]!)

  let empty: [String: Int] = [:]
  print("empty dictionary:", empty.count)

  // Without a contextual type.
  let inferred = [1: "one", 2: "two"]
  print("inferred:", inferred.count, inferred[2]!)

  do throws(MyErr) {
    let tracked: [String: Tracked] =
      ["a": try make("a"), "b": try make("b", failing: true)]
    print("unexpected", tracked.count)
  } catch {
    print("caught MyErr in Dictionary literal")
  }
}

// An 'async' value can't be evaluated in the exactly-once closure, so this
// uses Dictionary's ExpressibleByDictionaryLiteral initializer instead.
@available(SwiftStdlib 6.6, *)
func asyncFallback() async {
  let d: [String: Int] = ["a": await asyncInt(1), "b": 2]
  print("async dictionary:", d.count, d["a"]!)
}

@main
struct Main {
  static func main() async throws {
    guard #available(SwiftStdlib 6.6, *) else {
      fatalError("requires the Swift 6.6 standard library")
    }

    // CHECK: capacity: 3
    // CHECK-NEXT: ints: 3 a 1 c 3
    ints()

    // CHECK-NEXT: NC(var v) deinit
    // CHECK-NEXT: capacity: 2
    // CHECK-NEXT: noncopyable: 2 let k var v2 temp key temp value
    // CHECK-NEXT: NC(let k) deinit
    // CHECK-NEXT: NC(temp key) deinit
    // CHECK-NEXT: NC(var v2) deinit
    // CHECK-NEXT: NC(temp value) deinit
    noncopyableLocals()

    // CHECK-NEXT: capacity: 3
    // CHECK-NEXT: evaluating key first
    // CHECK-NEXT: evaluating first
    // CHECK-NEXT: evaluating key second
    // CHECK-NEXT: evaluating second
    // CHECK-NEXT: Tracked(first) deinit
    // CHECK-NEXT: caught MyErr
    throwingPartway()

    // CHECK-NEXT: capacity: 2
    // CHECK-NEXT: untyped: 2
    print("untyped:", try throwingUntyped())

    // CHECK-NEXT: capacity: 1
    // CHECK-NEXT: closures: x10 11
    closureInElement()

    // CHECK-NEXT: capacity: 2
    // CHECK-NEXT: generic: 2
    print("generic:", generic(Pairs<String, Int>.self).keys.count)

    // CHECK-NEXT: dictionary: 3 1 2 3
    // CHECK-NEXT: empty dictionary: 0
    // CHECK-NEXT: inferred: 2 two
    // CHECK-NEXT: evaluating a
    // CHECK-NEXT: evaluating b
    // CHECK-NEXT: Tracked(a) deinit
    // CHECK-NEXT: caught MyErr in Dictionary literal
    dictionaryLiteral()

    // CHECK-NEXT: async dictionary: 2 1
    await asyncFallback()
  }
}
