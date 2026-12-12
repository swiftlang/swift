import Methods

extension Stats {
  // static int Stats::sum(const int *p, int n);
  @cxx @implementation
  public static func sum(_ p: Span<Cell<CInt>>) -> CInt {
    var sum: CInt = 0
    for i in p.indices { sum += p[i].value }
    return sum
  }

  // static void Stats::fill(int *p, int n, int value);
  @cxx @implementation
  public static func fill(_ p: Span<MutableCell<CInt>>, _ value: CInt) {
    for i in p.indices { p[i].value = value }
  }

  // static int Stats::weighted(const int *p, int n, int weight);
  @cxx(weighted) @implementation
  public static func scale(
    values p: Span<Cell<CInt>>, by weight: CInt
  ) -> CInt {
    return sum(p) * weight
  }

  // static int Stats::total(const int *p, int n);
  @cxx @implementation
  public static func total(_ p: Span<Cell<CInt>>) -> CInt {
    return sum(p) + 1000
  }

  // static long long Stats::total(const long long *p, int n);
  @cxx @implementation
  public static func total(_ p: Span<Cell<CLongLong>>) -> CLongLong {
    var sum: CLongLong = 2000
    for i in p.indices { sum += p[i].value }
    return sum
  }

  // static int Stats::total(int x);
  @cxx @implementation
  public static func total(_ x: CInt) -> CInt {
    return -x
  }

  // static int Stats::biased(const int *p, int n, Stats stats);
  @cxx @implementation
  public static func biased(_ p: Span<Cell<CInt>>, _ stats: Stats) -> CInt {
    return sum(p) + stats.bias
  }

  // static int Stats::mixed(const int *p, int n);
  @cxx @implementation
  public static func mixed(_ p: Span<Cell<CInt>>) -> CInt {
    return CInt(p.count)
  }
}

extension Stats.Nested {
  // static int Stats::Nested::sum(const int *p, int n);
  @cxx @implementation
  public static func sum(_ p: Span<Cell<CInt>>) -> CInt {
    return Stats.sum(p) + 100
  }
}

extension Geometry.Shape {
  // static int Geometry::Shape::area(const int *p, int n);
  @cxx @implementation
  public static func area(_ p: Span<Cell<CInt>>) -> CInt {
    var area: CInt = 1
    for i in p.indices { area *= p[i].value }
    return area
  }
}

extension Node {
  // static int Node::sum(const int *p, int n);
  @cxx @implementation
  public static func sum(_ p: Span<Cell<CInt>>) -> CInt {
    return Stats.sum(p) + 200
  }
}

// Swift callers reach the safe functions by their parameter types and the
// C++ function by its own.

extension Stats {
  // static int Stats::sumFromSwift(int count);
  @cxx @implementation
  public static func sumFromSwift(_ count: CInt) -> CInt {
    let ints = Array(1...count)
    var result = sum(ints.span.cells())
    result += 10 * Nested.sum(ints.span.cells())
    result += 100 * scale(values: ints.span.cells(), by: 2)
    ints.withUnsafeBufferPointer { buffer in
      result += unsafe 1000 * sum(buffer.baseAddress!, count)
    }
    return result
  }
}
