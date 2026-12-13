import References

// void fillFrom(int *p, int n, const int &value);
@unsafe @cxx @implementation
public func fillFrom(_ p: Span<MutableCell<CInt>>, _ value: borrowing CInt) {
  for i in p.indices { p[i].value = copy value }
}

// void countInto(const int *p, int n, int &counter);
@unsafe @cxx @implementation
public func countInto(_ p: Span<Cell<CInt>>, _ counter: inout CInt) {
  counter += CInt(p.count)
}

// int sumWith(const int *p, int n, const Pair &pair);
@unsafe @cxx @implementation
public func sumWith(_ p: Span<Cell<CInt>>, _ pair: borrowing Pair) -> CInt {
  var sum = pair.first
  for i in p.indices { sum += p[i].value * pair.second }
  return sum
}

// void minMax(const int *p, int n, Pair &result);
@unsafe @cxx @implementation
public func minMax(_ p: Span<Cell<CInt>>, _ result: inout Pair) {
  for i in p.indices {
    result.first = min(result.first, p[i].value)
    result.second = max(result.second, p[i].value)
  }
}

// int sumTracked(const int *p, int n, const Tracked &tracked);
@unsafe @cxx @implementation
public func sumTracked(
  _ p: Span<Cell<CInt>>, _ tracked: borrowing Tracked
) -> CInt {
  return CInt(p.count) + tracked.value
}

// void storeTracked(const int *p, int n, Tracked &tracked);
@unsafe @cxx @implementation
public func storeTracked(_ p: Span<Cell<CInt>>, _ tracked: inout Tracked) {
  tracked.value = CInt(p.count)
}

// int sumNode(const int *p, int n, const Node &node);
@cxx @implementation
public func sumNode(_ p: Span<Cell<CInt>>, _ node: borrowing Node) -> CInt {
  return CInt(p.count) + node.value
}

// void storeNode(const int *p, int n, Node &node);
@cxx @implementation
public func storeNode(_ p: Span<Cell<CInt>>, _ node: Node) {
  node.value = CInt(p.count)
}

// int firstAfter(const int *p, int n, const int *const &cursor);
@unsafe @cxx @implementation
public func firstAfter(
  _ p: Span<Cell<CInt>>, _ cursor: borrowing UnsafePointer<CInt>
) -> CInt {
  return unsafe cursor[p.count]
}

// void advance(const int *p, int n, const int *&cursor);
@unsafe @cxx @implementation
public func advance(
  _ p: Span<Cell<CInt>>, _ cursor: inout UnsafePointer<CInt>
) {
  unsafe cursor += p.count
}

// void scaleInto(const int *p, int n, const int &factor, int &result);
@unsafe @cxx(scaleInto) @implementation
public func scale(
  _ p: Span<Cell<CInt>>, by factor: borrowing CInt, into result: inout CInt
) {
  for i in p.indices { result += p[i].value * factor }
}

extension Maths {
  // void Maths::sumInto(const int *p, int n, int &result);
  @unsafe @cxx @implementation
  public static func sumInto(_ p: Span<Cell<CInt>>, _ result: inout CInt) {
    for i in p.indices { result += p[i].value }
  }
}

extension Accumulator {
  // static void Accumulator::reset(const int *p, int n,
  //                                Accumulator &accumulator);
  @unsafe @cxx @implementation
  public static func reset(
    _ p: Span<Cell<CInt>>, _ accumulator: inout Accumulator
  ) {
    accumulator.total = CInt(p.count)
  }

  // int Accumulator::scaled(const int *p, int n, const int &factor) const;
  @unsafe @cxx @implementation
  public func scaled(
    _ p: Span<Cell<CInt>>, _ factor: borrowing CInt
  ) -> CInt {
    var sum = total
    for i in p.indices { sum += p[i].value * factor }
    return sum
  }

  // void Accumulator::drain(const int *p, int n, Accumulator &other);
  @unsafe @cxx @implementation
  public mutating func drain(
    _ p: Span<Cell<CInt>>, _ other: inout Accumulator
  ) {
    total += other.total + CInt(p.count)
    other.total = 0
  }
}

// Swift callers reach the safe functions by their parameter types.

// int referencesFromSwift(int count);
@cxx @implementation
public func referencesFromSwift(_ count: CInt) -> CInt {
  let ints = Array(1...count)
  var counter: CInt = 0
  unsafe countInto(ints.span.cells(), &counter)
  var result: CInt = 0
  let factor: CInt = 10
  unsafe scale(ints.span.cells(), by: factor, into: &result)
  let pair = Pair(first: 1000, second: 1)
  result += unsafe sumWith(ints.span.cells(), pair)
  var accumulator = Accumulator(total: 0)
  unsafe Accumulator.reset(ints.span.cells(), &accumulator)
  result += unsafe accumulator.scaled(ints.span.cells(), factor) * 1000
  return result + counter * 1_000_000 + accumulator.total * 10_000_000
}
