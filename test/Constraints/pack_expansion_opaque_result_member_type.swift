// RUN: %target-typecheck-verify-swift -target %target-swift-5.9-abi-triple

// Member types of an opaque result type whose generic arguments contain a
// pack expansion must be flattened once the pack is resolved, so that they
// match the equivalent concrete tuple type.

protocol P<Value> {
  associatedtype Value
}

struct Leaf<T>: P {
  typealias Value = T
}

struct TupleP<each D: P>: P {
  typealias Value = (repeat (each D).Value)
  init(_ d: repeat each D) {}
}

struct Mapped<Base: P, Output>: P {
  typealias Value = Output
}

extension P {
  func map<Output>(_ fn: @escaping (Value) -> Output) -> Mapped<Self, Output> {
    fatalError()
  }

  func reversibleMap<Output>(
    forward: @escaping (Value) -> Output,
    backward: @escaping (Output) -> Value?
  ) -> Mapped<Self, Output> {
    fatalError()
  }
}

func concreteTuple<First: P, Second: P, each Rest: P>(
  _ first: First, _ second: Second, _ rest: repeat each Rest
) -> TupleP<First, Second, repeat each Rest> {
  TupleP(first, second, repeat each rest)
}

func packOnly<each D: P>(_ d: repeat each D) -> TupleP<repeat each D> {
  TupleP(repeat each d)
}

typealias Values<each D: P> = (repeat (each D).Value)

func aliasedTuple<First: P, Second: P, each Rest: P>(
  _ first: First, _ second: Second, _ rest: repeat each Rest
) -> some P<Values<First, Second, repeat each Rest>> {
  TupleP(first, second, repeat each rest)
}

extension P {
  static func leaf<T>(_: T.Type) -> Self where Self == Leaf<T> { Leaf() }
}

func tuple<First: P, Second: P, each Rest: P>(
  _ first: First, _ second: Second, _ rest: repeat each Rest
) -> some P<(First.Value, Second.Value, repeat (each Rest).Value)> {
  TupleP(first, second, repeat each rest)
}

struct S2 { var a: Int; var b: String }
struct S3 { var a: Int; var b: String; var c: Bool }
struct S4 { var a: Int; var b: String; var c: Bool; var d: Double }

func testTypedClosureParameter() {
  _ = tuple(Leaf<Int>(), Leaf<String>()).map { (t: (Int, String)) in t.1 }
  _ = tuple(Leaf<Int>(), Leaf<String>(), Leaf<Bool>()).map {
    (t: (Int, String, Bool)) in t.2
  }
  _ = tuple(Leaf<Int>(), Leaf<String>(), Leaf<Bool>(), Leaf<Double>()).map {
    (t: (Int, String, Bool, Double)) in t.3
  }
}

func testAnonymousClosureParameters() {
  _ = tuple(Leaf<Int>(), Leaf<String>()).reversibleMap(
    forward: { S2(a: $0.0, b: $0.1) },
    backward: { ($0.a, $0.b) })
  _ = tuple(Leaf<Int>(), Leaf<String>(), Leaf<Bool>()).reversibleMap(
    forward: { S3(a: $0.0, b: $0.1, c: $0.2) },
    backward: { ($0.a, $0.b, $0.c) })
  _ = tuple(Leaf<Int>(), Leaf<String>(), Leaf<Bool>(), Leaf<Double>())
    .reversibleMap(
      forward: { S4(a: $0.0, b: $0.1, c: $0.2, d: $0.3) },
      backward: { ($0.a, $0.b, $0.c, $0.d) })
}

// The member type is reached through a type alias here.
func testConcreteResult() {
  _ = concreteTuple(Leaf<Int>(), Leaf<String>()).map { (t: (Int, String)) in t.1 }
  _ = concreteTuple(Leaf<Int>(), Leaf<String>(), Leaf<Bool>(), Leaf<Double>())
    .map { (t: (Int, String, Bool, Double)) in t.3 }
  _ = concreteTuple(Leaf<Int>(), Leaf<String>(), Leaf<Bool>(), Leaf<Double>())
    .map { $0.3 }
}

func testPackOnly() {
  _ = packOnly().map { (t: ()) in t }
  _ = packOnly(Leaf<Int>()).map { (t: Int) in t }
  _ = packOnly(Leaf<Int>(), Leaf<String>()).map { (t: (Int, String)) in t.1 }
}

func testAliasedOpaqueResult() {
  _ = aliasedTuple(Leaf<Int>(), Leaf<String>()).map { (t: (Int, String)) in t.1 }
  _ = aliasedTuple(Leaf<Int>(), Leaf<String>(), Leaf<Bool>(), Leaf<Double>())
    .map { (t: (Int, String, Bool, Double)) in t.3 }
}

let implicitMemberArguments: some P<S4> = tuple(
  .leaf(Int.self), .leaf(String.self), .leaf(Bool.self), .leaf(Double.self)
).reversibleMap(
  forward: { S4(a: $0.0, b: $0.1, c: $0.2, d: $0.3) },
  backward: { ($0.a, $0.b, $0.c, $0.d) })

// The element type of a sequence is a tuple of member types of a pack.
struct ZipSequence<each T: Sequence>: Sequence, IteratorProtocol {
  init(_ t: repeat each T) {}
  mutating func next() -> (repeat (each T).Element)? { nil }
}

func testSequenceElement() {
  let _: [(Int, String)] = ZipSequence([1], ["a"]).map { $0 }
  _ = ZipSequence([1], ["a"]).map { (x: (Int, String)) in x }
}

func testMismatch() {
  _ = tuple(Leaf<Int>(), Leaf<String>(), Leaf<Bool>(), Leaf<Double>()).map {
    // expected-error@-1 {{cannot convert value of type '((Int, String, Bool, Int)) -> Int' to expected argument type '((Leaf<Int>.Value, Leaf<String>.Value, Leaf<Bool>.Value, Leaf<Double>.Value)) -> Int'}}
    (t: (Int, String, Bool, Int)) in t.3
  }
}
