import ForeignReference

func sumSpan(_ p: Span<Cell<CInt>>) -> CInt {
  var sum: CInt = 0
  for i in p.indices { sum += p[i].value }
  return sum
}

extension Counter {
  // int Counter::sum(const int *p, int n) const;
  @cxx @implementation
  public func sum(_ p: Span<Cell<CInt>>) -> CInt { value + sumSpan(p) }

  // void Counter::add(const int *p, int n);
  @cxx @implementation
  public func add(_ p: Span<Cell<CInt>>) { value += sumSpan(p) }

  // void Counter::fill(int *p, int n) const;
  @cxx @implementation
  public func fill(_ p: Span<MutableCell<CInt>>) {
    for i in p.indices { p[i].value = value }
  }

  // int Counter::weighted(const int *p, int n, int weight) const;
  @cxx(weighted) @implementation
  public func scale(values p: Span<Cell<CInt>>, by weight: CInt) -> CInt {
    value + weight * sumSpan(p)
  }

  // int Counter::total(const int *p, int n) const;
  @cxx @implementation
  public func total(_ p: Span<Cell<CInt>>) -> CInt { 1000 + sumSpan(p) }

  // long long Counter::total(const long long *p, int n) const;
  @cxx @implementation
  public func total(_ p: Span<Cell<CLongLong>>) -> CLongLong {
    var sum: CLongLong = 2000
    for i in p.indices { sum += p[i].value }
    return sum
  }

  // int Counter::join(const int *p, int n, Counter *other) const;
  @cxx @implementation
  public func join(_ p: Span<Cell<CInt>>, _ other: Counter) -> CInt {
    value + other.value + sumSpan(p)
  }

  // int Counter::joinNullable(const int *p, int n, Counter *other) const;
  @cxx @implementation
  public func joinNullable(_ p: Span<Cell<CInt>>, _ other: Counter?) -> CInt {
    other?.value ?? -1
  }

  // int Counter::joinReference(const int *p, int n, const Counter &other) const;
  @cxx @implementation
  public func joinReference(
    _ p: Span<Cell<CInt>>, _ other: borrowing Counter
  ) -> CInt {
    value + other.value
  }

  // Counter *Counter::retained(const int *p, int n);
  @cxx @implementation
  public func retained(_ p: Span<Cell<CInt>>) -> Counter { self }

  // Counter *Counter::nullableRetained(const int *p, int n);
  @cxx @implementation
  public func nullableRetained(_ p: Span<Cell<CInt>>) -> Counter? {
    p.isEmpty ? nil : self
  }

  // static Counter *Counter::larger(const int *p, int n, Counter *first,
  //                                 Counter *second);
  @cxx @implementation
  public static func larger(
    _ p: Span<Cell<CInt>>, _ first: Counter, _ second: Counter
  ) -> Counter {
    // Calls the safe functions, not the C++ methods.
    first.sum(p) >= second.sum(p) ? first : second
  }
}

extension Singleton {
  // int Singleton::sum(const int *p, int n) const;
  @cxx @implementation
  public func sum(_ p: Span<Cell<CInt>>) -> CInt { value + sumSpan(p) }

  // Singleton *Singleton::itself(const int *p, int n) const;
  @cxx @implementation
  public func itself(_ p: Span<Cell<CInt>>) -> Singleton { self }
}

extension Base {
  // int Base::inherited(const int *p, int n) const;
  @cxx @implementation
  public func inherited(_ p: Span<Cell<CInt>>) -> CInt { value + sumSpan(p) }

  // int Base::hiddenToo(const int *p, int n) const;
  @cxx @implementation
  public func hiddenToo(_ p: Span<Cell<CInt>>) -> CInt { 1 }
}

extension Derived {
  // int Derived::own(const int *p, int n) const;
  @cxx @implementation
  public func own(_ p: Span<Cell<CInt>>) -> CInt {
    // The safe function of the base class.
    100 + inherited(p)
  }

  // int Derived::hiddenToo(const int *p, int n) const;
  @cxx(hiddenToo) @implementation
  public func hiddenTooInDerived(_ p: Span<Cell<CInt>>) -> CInt {
    2 + hiddenToo(p)
  }
}
