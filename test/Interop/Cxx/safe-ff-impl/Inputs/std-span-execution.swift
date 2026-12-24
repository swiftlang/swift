import StdSpan

func sumCells(_ s: Span<Cell<CInt>>) -> CInt {
  var sum: CInt = 0
  for i in s.indices { sum += s[i].value }
  return sum
}

// int sumSpan(ConstSpanOfInt s);
@cxx @implementation
public func sumSpan(_ s: Span<Cell<CInt>>) -> CInt { sumCells(s) }

// void fillSpan(SpanOfInt s, int value);
@cxx @implementation
public func fillSpan(_ s: Span<MutableCell<CInt>>, _ value: CInt) {
  for i in s.indices { s[i].value = value }
}

// int countSpan(ConstSpanOfInt s);
@cxx(countSpan) @implementation
public func numberOfElements(in s: Span<Cell<CInt>>) -> CInt { CInt(s.count) }

// void copySpan(SpanOfInt destination, ConstSpanOfInt source);
@cxx @implementation
public func copySpan(
  _ destination: Span<MutableCell<CInt>>, _ source: Span<Cell<CInt>>
) {
  for i in source.indices where i < destination.count {
    destination[i].value = source[i].value
  }
}

// int dotProduct(ConstSpanOfInt a, const int *b, int n);
@cxx @implementation
public func dotProduct(
  _ a: Span<Cell<CInt>>, _ b: Span<Cell<CInt>>
) -> CInt {
  var result: CInt = 0
  for i in a.indices where i < b.count { result += a[i].value * b[i].value }
  return result
}

// void sumInto(ConstSpanOfInt s, int &result);
@unsafe @cxx @implementation
public func sumInto(_ s: Span<Cell<CInt>>, _ result: inout CInt) {
  result += sumCells(s)
}

// int sumKept(ConstSpanOfInt kept, ConstSpanOfInt s);
@cxx @implementation
public func sumKept(_ kept: ConstSpanOfInt, _ s: Span<Cell<CInt>>) -> CInt {
  CInt(kept.size()) * 100 + sumCells(s)
}

// void swapPairs(SpanOfPair s);
@cxx @implementation
public func swapPairs(_ s: Span<MutableCell<Pair>>) {
  for i in s.indices {
    let pair = s[i].value
    s[i].value = Pair(first: pair.second, second: pair.first)
  }
}

// int sumBoxes(ConstSpanOfIntBox s);
@cxx @implementation
public func sumBoxes(_ s: Span<Cell<IntBox>>) -> CInt {
  var sum: CInt = 0
  for i in s.indices { sum += s[i].value.value }
  return sum
}

// int countNonNull(ConstSpanOfPointer s);
@cxx @implementation
public func countNonNull(_ s: Span<Cell<UnsafePointer<CInt>?>>) -> CInt {
  var count: CInt = 0
  for i in s.indices where s[i].value != nil { count += 1 }
  return count
}

// int sumFour(ConstSpanOfFourInts s);
@cxx @implementation
public func sumFour(_ s: Span<Cell<CInt>>) -> CInt { sumCells(s) }

// void fillFour(SpanOfFourInts s);
@cxx @implementation
public func fillFour(_ s: Span<MutableCell<CInt>>) {
  for i in s.indices { s[i].value = CInt(i) }
}

extension Maths {
  // int Maths::sum(Ints s);
  @cxx @implementation
  public static func sum(_ s: Span<Cell<CInt>>) -> CInt { 1000 + sumCells(s) }
}

// int sumView(IntView s);
@cxx @implementation
public func sumView(_ s: Span<Cell<CInt>>) -> CInt { sumCells(s) }

// int pick(ConstSpanOfInt s);
@cxx(pick) @implementation
public func pickConst(_ s: Span<Cell<CInt>>) -> CInt { 1 }

// int pick(SpanOfInt s);
@cxx(pick) @implementation
public func pickMutable(_ s: Span<MutableCell<CInt>>) -> CInt { 2 }

extension Accumulator {
  // static int Accumulator::count(ConstSpanOfInt s);
  @cxx @implementation
  public static func count(_ s: Span<Cell<CInt>>) -> CInt { CInt(s.count) }

  // int Accumulator::sum(ConstSpanOfInt s) const;
  @unsafe @cxx @implementation
  public func sum(_ s: Span<Cell<CInt>>) -> CInt { total + sumCells(s) }

  // void Accumulator::add(ConstSpanOfInt s);
  @unsafe @cxx @implementation
  public mutating func add(_ s: Span<Cell<CInt>>) { total += sumCells(s) }
}

extension Shape {
  // virtual int Shape::area(ConstSpanOfInt s) const, the key function.
  @cxx @implementation
  public func area(_ s: Span<Cell<CInt>>) -> CInt { sides + sumCells(s) }

  // int Shape::scaled(ConstSpanOfInt s) const;
  @cxx @implementation
  public func scaled(_ s: Span<Cell<CInt>>) -> CInt { sides * sumCells(s) }
}

extension Square {
  // int Square::area(ConstSpanOfInt s) const override, the key function.
  @cxx @implementation
  public override func area(_ s: Span<Cell<CInt>>) -> CInt {
    400 + sumCells(s)
  }
}

// Swift callers.

// int spansFromSwift(int count);
@cxx @implementation
public func spansFromSwift(_ count: CInt) -> CInt {
  var ints = Array(1...count)
  var result = sumSpan(ints.span.cells())
  result += numberOfElements(in: ints.span.cells()) * 100
  result += Maths.sum(ints.span.cells()) * 1000
  var mutableSpan = ints.mutableSpan
  fillSpan(mutableSpan.mutableCells(), 7)
  return result + ints[0] * 10_000_000
}

// int callArea(Shape *shape, ConstSpanOfInt s);
@cxx @implementation
public func callArea(_ shape: Shape, _ s: ConstSpanOfInt) -> CInt {
  shape.area(s)
}
