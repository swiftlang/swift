import Consuming

// int consumesTracked(Tracked t);
@cxx @implementation
public func consumesTracked(_ t: consuming Tracked) -> Int32 { return t.value }

// int consumesMovable(Movable m);
@cxx @implementation
public func consumesMovable(_ m: consuming Movable) -> Int32 { return m.value }

// int consumesMoveOnly(MoveOnly m);
@cxx @implementation
public func consumesMoveOnly(_ m: consuming MoveOnly) -> Int32 { return m.value }

// int mutatesConsumedMoveOnly(MoveOnly m);
@cxx @implementation
public func mutatesConsumedMoveOnly(_ m: consuming MoveOnly) -> Int32 {
  m.value += 1
  return m.value
}

// int sinksConsumedMoveOnly(MoveOnly m);
@cxx @implementation
public func sinksConsumedMoveOnly(_ m: consuming MoveOnly) -> Int32 {
  let v = m.value
  sinkMoveOnly(m)
  return v
}

extension Adder {
  // int addsConsumed(MoveOnly m) const;
  @unsafe @cxx @implementation
  public func addsConsumed(_ m: consuming MoveOnly) -> Int32 {
    return base + m.value
  }
}

nonisolated(unsafe) var storedMoveOnly: MoveOnly? = nil

// void storesConsumedMoveOnly(MoveOnly m);
@cxx @implementation
public func storesConsumedMoveOnly(_ m: consuming MoveOnly) {
  storedMoveOnly = consume m
}

// int storedMoveOnlyValue();
@cxx @implementation
public func storedMoveOnlyValue() -> Int32 {
  switch storedMoveOnly {
  case .some(let m): return m.value
  case .none: return -2
  }
}

// void dropStoredMoveOnly();
@cxx @implementation
public func dropStoredMoveOnly() { storedMoveOnly = nil }

// Moves its argument into a struct, out of it, and through an optional. It is
// never specialized, so the moves go through the value witnesses of `T`.
struct Wrapped<T: ~Copyable>: ~Copyable {
  var payload: T
  consuming func unwrap() -> T { payload }
}

@_semantics("optimize.sil.specialize.generic.never")
@inline(never)
func shuffle<T: ~Copyable>(
  _ x: consuming T, _ read: (borrowing T) -> Int32
) -> Int32 {
  var optional: T? = Wrapped(payload: x).unwrap()
  switch optional.take() {
  case .some(let y): return read(y)
  case .none: return -1
  }
}

// int consumesSelfRefGenerically(SelfRef s);
@cxx @implementation
public func consumesSelfRefGenerically(_ s: consuming SelfRef) -> Int32 {
  return shuffle(s) { $0.get() }
}

// int relocatesSelfRef(SelfRef s);
@cxx @implementation
public func relocatesSelfRef(_ s: consuming SelfRef) -> Int32 {
  let first = UnsafeMutablePointer<SelfRef>.allocate(capacity: 1)
  first.initialize(to: s)
  let second = UnsafeMutablePointer<SelfRef>.allocate(capacity: 1)
  second.moveInitialize(from: first, count: 1)
  first.deallocate()
  let moved = second.move()
  second.deallocate()
  return moved.get()
}

// SelfRef passesThroughSelfRef(SelfRef s);
@cxx @implementation
public func passesThroughSelfRef(_ s: consuming SelfRef) -> SelfRef { return s }

// int chainsSelfRef(SelfRef s);
// Swift calls another C++ function that Swift implements.
@cxx @implementation
public func chainsSelfRef(_ s: consuming SelfRef) -> Int32 {
  return chainedSelfRef(s) + 100
}

// int chainedSelfRef(SelfRef s);
@cxx @implementation
public func chainedSelfRef(_ s: consuming SelfRef) -> Int32 { return s.get() }
