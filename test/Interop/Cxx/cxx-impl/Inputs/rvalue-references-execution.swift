import RValueReferences

nonisolated(unsafe) var storedMovable: Movable? = nil

// int readsMovable(Movable &&m);
@cxx @implementation
public func readsMovable(consuming m: consuming Movable) -> CInt {
  return m.value
}

// int mutatesMovable(Movable &&m);
@cxx @implementation
public func mutatesMovable(consuming m: consuming Movable) -> CInt {
  m.value += 10
  return m.value
}

// int storesMovable(Movable &&m);
@cxx @implementation
public func storesMovable(consuming m: consuming Movable) -> CInt {
  storedMovable = consume m
  return storedMovable!.value
}

// void dropStoredMovable();
@cxx @implementation
public func dropStoredMovable() { storedMovable = nil }

// int forwardsMovable(Movable &&m);
@cxx @implementation
public func forwardsMovable(consuming m: consuming Movable) -> CInt {
  return sinkMovable(consuming: consume m)
}

// int forwardsMovableIf(Movable &&m, bool take);
@cxx @implementation
public func forwardsMovableIf(consuming m: consuming Movable, _ take: Bool)
  -> CInt {
  return take ? sinkMovable(consuming: consume m) : m.value
}

// int readsMovableAroundPoke(Movable &&m);
@cxx @implementation
public func readsMovableAroundPoke(consuming m: consuming Movable) -> CInt {
  let before = m.value
  pokeCallersMovable()
  return before * 100 + m.value
}

// int readsMoveOnly(MoveOnly &&m);
@cxx @implementation
public func readsMoveOnly(consuming m: consuming MoveOnly) -> CInt {
  return m.value
}

// int forwardsMoveOnly(MoveOnly &&m);
@cxx @implementation
public func forwardsMoveOnly(consuming m: consuming MoveOnly) -> CInt {
  return sinkMoveOnly(consuming: consume m)
}

// int readsTwo(Movable &&a, MoveOnly &&b);
@cxx @implementation
public func readsTwo(consuming a: consuming Movable, consuming b: consuming MoveOnly)
  -> CInt {
  return a.value * 10 + b.value
}

// int incrementsInt(int &&x);
@cxx @implementation
public func incrementsInt(consuming x: consuming CInt) -> CInt {
  x += 1
  return x
}

// int incrementsTrivial(Trivial &&t);
@cxx @implementation
public func incrementsTrivial(consuming t: consuming Trivial) -> CInt {
  t.value += 1
  return t.value
}

// int incrementsTrivialMoveOnly(TrivialMoveOnly &&m);
@cxx @implementation
public func incrementsTrivialMoveOnly(consuming m: consuming TrivialMoveOnly)
  -> CInt {
  m.value += 1
  return m.value
}

// int clearsPointer(int *&&p);
@cxx @implementation
public func clearsPointer(consuming p: consuming UnsafeMutablePointer<CInt>!) -> CInt {
  let value = p.pointee
  p = nil
  return value
}

// int readsConstMovable(const Movable &&m);
@unsafe @cxx @implementation
public func readsConstMovable(consuming m: borrowing Movable) -> CInt {
  return m.value
}

// int readsConstInt(const int &&x);
@unsafe @cxx @implementation
public func readsConstInt(consuming x: borrowing CInt) -> CInt { return copy x }

// int overloaded(const Movable &m);
@unsafe @cxx @implementation
public func overloaded(_ m: borrowing Movable) -> CInt { return 1 }

// int overloaded(Movable &&m);
@cxx @implementation
public func overloaded(consuming m: consuming Movable) -> CInt { return 2 }

extension Widget {
  // int Widget::readsThis() &&;
  @cxx @implementation
  public consuming func readsThis() -> CInt { return value }

  // int Widget::mutatesThis() &&;
  @cxx @implementation
  public consuming func mutatesThis() -> CInt {
    value += 10
    return value
  }

  // int Widget::forwardsThis() &&;
  @cxx @implementation
  public consuming func forwardsThis() -> CInt {
    return sinkWidget(consuming: consume self)
  }

  // int Widget::readsConstThis() const &&;
  @unsafe @cxx @implementation
  public func readsConstThis() -> CInt { return value }

  // int Widget::addsMovable(Movable &&m);
  @unsafe @cxx @implementation
  public mutating func addsMovable(consuming m: consuming Movable) -> CInt {
    value += m.value
    return value
  }

  // int Widget::get() const &;
  @unsafe @cxx @implementation
  public func get() -> CInt { return value }

  // int Widget::get() &&;
  @cxx(get) @implementation
  public consuming func getConsuming() -> CInt { return value * 100 }
}

extension MoveOnly {
  // int MoveOnly::readsThis() &&;
  @cxx @implementation
  public consuming func readsThis() -> CInt { return value }
}

extension Trivial {
  // int Trivial::readsThis() &&;
  @cxx @implementation
  public consuming func readsThis() -> CInt {
    value += 1
    return value
  }
}

extension TrivialMoveOnly {
  // int TrivialMoveOnly::incrementsThis() &&;
  @cxx @implementation
  public consuming func incrementsThis() -> CInt {
    value += 1
    return value
  }
}

extension SinkBase {
  // virtual int SinkBase::sinks(Movable &&m);
  @unsafe @cxx @implementation
  public mutating func sinks(consuming m: consuming Movable) -> CInt {
    return base + m.value
  }
}

extension SinkDerived {
  // int SinkDerived::sinks(Movable &&m) override;
  @unsafe @cxx @implementation
  public mutating func sinks(consuming m: consuming Movable) -> CInt {
    return base * 10 + sinkMovable(consuming: consume m)
  }
}
