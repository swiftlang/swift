import Namespaces

extension Outer {
  // int Outer::sum(const int *p, int n);
  @cxx @implementation
  public static func sum(_ p: Span<Cell<CInt>>) -> CInt {
    var sum: CInt = 0
    for i in p.indices { sum += p[i].value }
    return sum
  }

  // void Outer::fill(int *p, int n, int value);
  @cxx @implementation
  public static func fill(_ p: Span<MutableCell<CInt>>, _ value: CInt) {
    for i in p.indices { p[i].value = value }
  }

  // int Outer::weighted(const int *p, int n, int weight);
  @cxx(weighted) @implementation
  public static func scale(
    values p: Span<Cell<CInt>>, by weight: CInt
  ) -> CInt {
    return sum(p) * weight
  }

  // int Outer::total(const int *p, int n);
  @cxx @implementation
  public static func total(_ p: Span<Cell<CInt>>) -> CInt {
    return sum(p) + 1000
  }

  // long long Outer::total(const long long *p, int n);
  @cxx @implementation
  public static func total(_ p: Span<Cell<CLongLong>>) -> CLongLong {
    var sum: CLongLong = 2000
    for i in p.indices { sum += p[i].value }
    return sum
  }

  // int Outer::total(int x);
  @cxx @implementation
  public static func total(_ x: CInt) -> CInt {
    return -x
  }

  // int Outer::v1::versioned(const int *p, int n);
  @cxx @implementation
  public static func versioned(_ p: Span<Cell<CInt>>) -> CInt {
    return CInt(p.count)
  }

  // int Outer::reopened(const int *p, int n);
  @cxx @implementation
  public static func reopened(_ p: Span<Cell<CInt>>) -> CInt {
    return -CInt(p.count)
  }
}

extension Outer.Inner {
  // int Outer::Inner::sum(const int *p, int n);
  @cxx @implementation
  public static func sum(_ p: Span<Cell<CInt>>) -> CInt {
    return Outer.sum(p) + 100
  }
}

// int sum(const int *p, int n);
@cxx @implementation
public func sum(_ p: Span<Cell<CInt>>) -> CInt {
  return Outer.sum(p) + 10
}

// Swift callers reach the safe functions by their parameter types and the
// C++ function by its own.

func sumAtTheTopLevel(_ ints: [CInt]) -> CInt {
  return sum(ints.span.cells())
}

extension Outer {
  // int Outer::sumFromSwift(int count);
  @cxx @implementation
  public static func sumFromSwift(_ count: CInt) -> CInt {
    let ints = Array(1...count)
    var result = sum(ints.span.cells())
    result += 10 * Inner.sum(ints.span.cells())
    result += 100 * sumAtTheTopLevel(ints)
    result += 1000 * scale(values: ints.span.cells(), by: 2)
    ints.withUnsafeBufferPointer { buffer in
      result += unsafe 10000 * sum(buffer.baseAddress!, count)
    }
    return result
  }
}
