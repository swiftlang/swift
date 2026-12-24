import Functions

// int sumSpan(const int *p, int n);
@cxx @implementation
public func sumSpan(_ p: Span<Cell<CInt>>) -> CInt {
  var sum: CInt = 0
  for i in p.indices { sum += p[i].value }
  return sum
}

// void fillSpan(int *p, int n, int value);
@cxx @implementation
public func fillSpan(_ p: Span<MutableCell<CInt>>, _ value: CInt) {
  for i in p.indices { p[i].value = value }
}

// A `restrict` pointer is a plain span.

// int sumRestrict(const int *restrict p, int n);
@cxx @implementation
public func sumRestrict(_ p: Span<CInt>) -> CInt {
  var sum: CInt = 0
  for i in p.indices { sum += p[i] }
  return sum
}

// void fillRestrict(int *restrict p, int n, int value);
@cxx @implementation
public func fillRestrict(_ p: inout MutableSpan<CInt>, _ value: CInt) {
  for i in p.indices { p[i] = value }
}

// int sumRestrictBytes(const void *restrict p, int n);
@cxx @implementation
public func sumRestrictBytes(_ p: RawSpan) -> CInt {
  var sum: CInt = 0
  for i in 0..<p.byteCount {
    sum += CInt(p.unsafeLoad(fromByteOffset: i, as: UInt8.self))
  }
  return sum
}

// A pointer that may escape is a buffer pointer.

// const int *findAny(const int *p, int n, const int *values, int m);
@cxx @implementation
public func findAny(
  _ p: UnsafeBufferPointer<CInt>, _ values: Span<Cell<CInt>>
) -> UnsafePointer<CInt>? {
  for i in unsafe p.indices {
    for j in values.indices where unsafe p[i] == values[j].value {
      return unsafe p.baseAddress! + i
    }
  }
  return nil
}

// int &elementAfter(int *p, int n, const int *prefix, int m);
@cxx @implementation
public func elementAfter(
  _ p: UnsafeMutableBufferPointer<CInt>, _ prefix: Span<Cell<CInt>>
) -> UnsafeMutablePointer<CInt> {
  return unsafe p.baseAddress! + prefix.count
}

// int sumEscapingShared(const int *p, const int *q, int n);
@cxx @implementation
public func sumEscapingShared(
  _ p: UnsafeBufferPointer<CInt>, _ q: Span<Cell<CInt>>
) -> CInt {
  var sum = sumSpan(q)
  for i in q.indices { sum += unsafe p[i] }
  return sum
}

// int sumBuffer(const int *p, int n);
@cxx @implementation
public func sumBuffer(_ p: UnsafeBufferPointer<CInt>) -> CInt {
  var sum: CInt = 0
  for i in unsafe p.indices { sum += unsafe p[i] }
  return sum
}

// int sumNullable(const int *p, int n);
@cxx @implementation
public func sumNullable(_ p: Span<Cell<CInt>>) -> CInt {
  return p.isEmpty ? -1 : sumSpan(p)
}

// int sumOrNull(const int *p, int n);
@cxx @implementation
public func sumOrNull(_ p: Span<Cell<CInt>>?) -> CInt {
  guard let p else { return -1 }
  return sumSpan(p)
}

// int sumShared(const int *p, const int *q, int n);
@cxx @implementation
public func sumShared(
  _ p: Span<Cell<CInt>>, _ q: Span<Cell<CInt>>
) -> CInt {
  return sumSpan(p) + sumSpan(q)
}

// int sumScaled(const int *p, int n, int scale);
@cxx @implementation
public func sumScaled(
  _ p: Span<Cell<CInt>>, _ n: CInt, _ scale: CInt
) -> CInt {
  return CInt(p.count) * 1000 + n * 100 + scale
}

// int sumFour(const int *p);
@cxx @implementation
public func sumFour(_ p: Span<Cell<CInt>>) -> CInt { sumSpan(p) }

// int sumCast(const int *p, int n);
@cxx @implementation
public func sumCast(_ p: Span<Cell<CInt>>, _ n: CInt) -> CInt {
  return sumSpan(p) * 100 + n
}

// int sumCountFirst(int n, const int *p);
@cxx @implementation
public func sumCountFirst(_ p: Span<Cell<CInt>>) -> CInt { sumSpan(p) }

// int sumLongCount(const int *p, long long n);
@cxx @implementation
public func sumLongCount(_ p: Span<Cell<CInt>>) -> CInt { sumSpan(p) }

// int sumRenamed(const int *p, int n);
@cxx(sumRenamed) @implementation
public func sumRenamedImpl(_ p: Span<Cell<CInt>>) -> CInt { sumSpan(p) }

// int sumLabeled(const int *p, int n, int scale);
@cxx @implementation
public func sumLabeled(
  values p: Span<Cell<CInt>>, scale: CInt
) -> CInt {
  return sumSpan(p) * scale
}

// int sumWithPair(const int *p, int n, Pair pair);
@cxx @implementation
public func sumWithPair(_ p: Span<Cell<CInt>>, _ pair: Pair) -> CInt {
  return sumSpan(p) + pair.first * pair.second
}

// int sumWithTracked(Tracked tracked, const int *p, int n);
@cxx @implementation
public func sumWithTracked(
  _ tracked: Tracked, _ p: Span<Cell<CInt>>
) -> CInt {
  return sumSpan(p) + tracked.value
}

// extern "C" int sumExternC(const int *p, int n);
@cxx @implementation
public func sumExternC(_ p: Span<Cell<CInt>>) -> CInt { sumSpan(p) }

// int sumInternal(const int *p, int n);
@cxx @implementation
func sumInternal(_ p: Span<Cell<CInt>>) -> CInt { sumSpan(p) }

// int sumWithNode(SafeNode *node, const int *p, int n);
@cxx @implementation
public func sumWithNode(
  _ node: SafeNode, _ p: Span<Cell<CInt>>
) -> CInt {
  return sumSpan(p) + node.value
}

// The C++ caller may pass the same memory for both spans.

// int fillThenSum(int *p, int n, const int *q, int m);
@cxx @implementation
public func fillThenSum(
  _ p: Span<MutableCell<CInt>>, _ q: Span<Cell<CInt>>
) -> CInt {
  let before = sumSpan(q)
  for i in p.indices { p[i].value = 1 }
  return sumSpan(q) - before
}

// A Swift caller calls the safe implementation, not the C++ function.

// int sumFromSwift(int count);
@cxx @implementation
public func sumFromSwift(_ count: CInt) -> CInt {
  let values = Array(1...count)
  return sumSpan(values.span.cells())
}
