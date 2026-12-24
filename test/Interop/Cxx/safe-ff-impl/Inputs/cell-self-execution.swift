import CellSelf

extension Ref<Cell<Counter>> {
  // int Counter::sum(const int *p, int n) const;
  @cxx @implementation
  public func sum(_ p: Span<Cell<CInt>>) -> CInt {
    var sum = value.value.count
    for i in p.indices { sum += p[i].value }
    return sum
  }

  // int Counter::which(const int *p, int n) const;
  @cxx @implementation
  public func which(_ p: Span<Cell<CInt>>) -> CInt {
    return 100 + value.value.count
  }

  // int Counter::measure(const int *p, int n) const;
  @cxx @implementation
  public func measure(_ p: Span<Cell<CInt>>) -> CInt {
    return CInt(p.count)
  }

  // int Counter::measure(const long long *p, int n) const;
  @cxx @implementation
  public func measure(_ p: Span<Cell<CLongLong>>) -> CInt {
    return -CInt(p.count)
  }

  // int Counter::measure(int x) const;
  @cxx @implementation
  public func measure(_ x: CInt) -> CInt {
    return x + value.value.count
  }

  // int Counter::weighted(const int *p, int n, int weight) const;
  @cxx(weighted) @implementation
  public func scale(values p: Span<Cell<CInt>>, by weight: CInt) -> CInt {
    var sum: CInt = 0
    for i in p.indices { sum += p[i].value }
    return sum * weight + value.value.count
  }

  // int Counter::stored(const int *p, int n) const;
  @cxx @implementation
  public func stored(_ p: UnsafeBufferPointer<CInt>) -> CInt {
    var sum: CInt = 0
    for i in unsafe p.indices { sum += unsafe p[i] }
    return 2 * sum
  }

  // void Counter::sumInto(int &result, const int *p, int n) const;
  @unsafe @cxx @implementation
  public func sumInto(_ result: inout CInt, _ p: Span<Cell<CInt>>) {
    result = value.value.count
    for i in p.indices { result += p[i].value }
  }

  // int Counter::mixed(const int *p, int n) const;
  @cxx @implementation
  public func mixed(_ p: Span<Cell<CInt>>) -> CInt {
    return 300 + value.value.count
  }
}

extension Ref<MutableCell<Counter>> {
  // void Counter::fill(int *p, int n);
  // Reads the count again after it writes the elements, which may be the
  // count.
  @cxx @implementation
  public func fill(_ p: Span<MutableCell<CInt>>) {
    let before = value.value.count
    for i in p.indices { p[i].value = before + 100 }
    value.value.count = value.value.count + 1
  }

  // int Counter::which(const int *p, int n);
  @cxx @implementation
  public func which(_ p: Span<Cell<CInt>>) -> CInt {
    return 200 + value.value.count
  }

  // void Counter::refill(int *restrict p, int n);
  @cxx @implementation
  public func refill(_ p: inout MutableSpan<CInt>) {
    for i in p.indices { p[i] = value.value.count }
    value.value.count += CInt(p.count)
  }
}

extension Counter {
  // int Counter::mixed(const int *p, int n);
  @unsafe @cxx @implementation
  public mutating func mixed(_ p: Span<Cell<CInt>>) -> CInt {
    count += 1
    return 400 + count
  }
}

extension Ref where Value == Cell<Tracked> {
  // int Tracked::sum(const int *p, int n) const;
  @cxx @implementation
  public func sum(_ p: Span<Cell<CInt>>) -> CInt {
    var sum = unsafe value.unsafeBorrow.value
    for i in p.indices { sum += p[i].value }
    return sum
  }
}

public typealias PointRef = Ref<MutableCell<Geometry.Point>>

extension PointRef {
  // void Geometry::Point::moveBy(const int *p, int n);
  @cxx @implementation
  public func moveBy(_ p: Span<Cell<CInt>>) {
    for i in p.indices { value.value.x += p[i].value }
  }
}

extension Ref<Cell<Shape>> {
  // virtual int Shape::area(const int *p, int n) const;
  @cxx @implementation
  public func area(_ p: Span<Cell<CInt>>) -> CInt {
    var sum = value.value.sides
    for i in p.indices { sum += p[i].value }
    return sum
  }

  // int Shape::plain(const int *p, int n) const;
  @cxx @implementation
  public func plain(_ p: Span<Cell<CInt>>) -> CInt {
    return CInt(p.count) + value.value.sides
  }
}

extension Ref<MutableCell<Shape>> {
  // virtual void Shape::grow(int *p, int n);
  @cxx @implementation
  public func grow(_ p: Span<MutableCell<CInt>>) {
    for i in p.indices { p[i].value = value.value.sides }
    value.value.sides += CInt(p.count)
  }
}

// A Swift caller reaches the safe methods through the `Ref`, and the C++
// method on the struct.

extension Ref<Cell<Counter>> {
  // int Counter::sumFromSwift(int count) const;
  @cxx @implementation
  public func sumFromSwift(_ count: CInt) -> CInt {
    let ints = Array(1...count)
    var result = sum(ints.span.cells())
    result += 10 * scale(values: ints.span.cells(), by: 2)
    ints.withUnsafeBufferPointer { buffer in
      result += unsafe 100 * value.value.sum(buffer.baseAddress!, count)
    }
    return result
  }
}
