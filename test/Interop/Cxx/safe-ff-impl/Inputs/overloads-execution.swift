import Overloads

// int total(const int *p, int n);
@cxx @implementation
public func total(_ p: Span<Cell<CInt>>) -> CInt {
  var sum: CInt = 0
  for i in p.indices { sum += p[i].value }
  return sum
}

// long long total(const long long *p, int n);
@cxx @implementation
public func total(_ p: Span<Cell<CLongLong>>) -> CLongLong {
  var sum: CLongLong = 1_000_000_000_000
  for i in p.indices { sum += p[i].value }
  return sum
}

// int total(const int *p, int n, int scale);
@cxx @implementation
public func total(_ p: Span<Cell<CInt>>, _ scale: CInt) -> CInt {
  return total(p) * scale
}

// int total(int x);
@cxx @implementation
public func total(_ x: CInt) -> CInt {
  return -x
}

// int touch(const int *p, int n);
@cxx @implementation
public func touch(_ p: Span<Cell<CInt>>) -> CInt {
  return CInt(p.count)
}

// int touch(int *p, int n);
@cxx @implementation
public func touch(_ p: Span<MutableCell<CInt>>) -> CInt {
  for i in p.indices { p[i].value += 100 }
  return -CInt(p.count)
}

// int scaled(const int *p, int n, int factor);
@cxx @implementation
public func scaled(_ p: Span<Cell<CInt>>, _ factor: CInt) -> CInt {
  return total(p) * factor
}

// double scaled(const int *p, int n, double factor);
@cxx @implementation
public func scaled(_ p: Span<Cell<CInt>>, _ factor: Double) -> Double {
  return Double(total(p)) * factor
}

// int count(const int *p, int n);
@cxx(count) @implementation
public func countInts(in p: Span<Cell<CInt>>) -> CInt {
  return CInt(p.count)
}

// int count(const long long *p, int n);
@cxx(count) @implementation
public func countLongs(in p: Span<Cell<CLongLong>>) -> CInt {
  return CInt(p.count) * 10
}

// int partial(const int *p, int n);
@cxx @implementation
public func partial(_ p: Span<Cell<CInt>>) -> CInt {
  return CInt(p.count)
}

// int partial(const long long *p, int n);
@cxx @implementation
public func partial(_ p: UnsafePointer<CLongLong>, _ n: CInt) -> CInt {
  return n * 10
}

// int generic(const int *p, int n);
@cxx @implementation
public func generic(_ p: Span<Cell<CInt>>) -> CInt {
  return CInt(p.count)
}

// int generic(const long long *p, int n);
@cxx @implementation
public func generic(_ p: Span<Cell<CLongLong>>) -> CInt {
  return CInt(p.count) * 10
}

// int byReference(const int *p, int n, Widget &w);
@unsafe @cxx @implementation
public func byReference(_ p: Span<Cell<CInt>>, _ w: inout Widget) -> CInt {
  w.value += CInt(p.count)
  return w.value
}

// int byReference(const int *p, int n, const Widget &w);
@unsafe @cxx(byReference) @implementation
public func byConstReference(
  _ p: Span<Cell<CInt>>, _ w: borrowing Widget
) -> CInt {
  return -w.value - CInt(p.count)
}

// Swift callers reach the safe functions by their parameter types and the
// C++ function by its own.

// int totalFromSwift(int count);
@cxx @implementation
public func totalFromSwift(_ count: CInt) -> CInt {
  let ints = Array(1...count)
  let longs = ints.map { CLongLong($0) }
  let plain = total(ints.span.cells())
  var sum = plain + total(ints.span.cells(), 10)
  if total(longs.span.cells()) == 1_000_000_000_000 + CLongLong(plain) {
    sum += 2000
  }
  sum += countInts(in: ints.span.cells()) + countLongs(in: longs.span.cells())
  ints.withUnsafeBufferPointer { buffer in
    sum += unsafe total(buffer.baseAddress!, count, 100)
  }
  return sum
}
