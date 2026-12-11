import Methods

extension Counter {
  // static Counter Counter::make(int v);
  @cxx @implementation
  public static func make(_ v: Int32) -> Counter { return Counter(value: v) }

  // int Counter::get() const;
  @unsafe @cxx @implementation
  public func get() -> Int32 { return value }

  // void Counter::add(int d);
  @unsafe @cxx @implementation
  public mutating func add(_ d: Int32) { value += d }

  // int Counter::overloadedByArity() const;
  @unsafe @cxx @implementation
  public func overloadedByArity() -> Int32 { return value }

  // int Counter::overloadedByArity(int x) const;
  @unsafe @cxx @implementation
  public func overloadedByArity(_ x: Int32) -> Int32 { return value + x }

  // int Counter::renamedTarget() const;
  @unsafe @cxx(renamedTarget) @implementation
  public func swiftRenamed() -> Int32 { return value * 2 }
}

extension Pair {
  // int Pair::adjust(int x) const;
  @unsafe @cxx @implementation
  public func adjust(_ x: Int32) -> Int32 { return value + x }

  // int Pair::adjust(int x);
  @unsafe @cxx(adjust) @implementation
  public mutating func adjustMutating(_ x: Int32) -> Int32 { value += x; return value }

  // int Pair::adjust(int x, int y);
  @unsafe @cxx @implementation
  public mutating func adjust(_ x: Int32, _ y: Int32) -> Int32 { value += x + y; return value }
}

extension Holder {
  // Triple Holder::spread(int k) const;
  @unsafe @cxx @implementation
  public func spread(_ k: Int32) -> Triple {
    return Triple(a: CLongLong(value), b: CLongLong(k), c: CLongLong(value + k))
  }

  // static Triple Holder::makeTriple(int a);
  @cxx @implementation
  public static func makeTriple(_ a: Int32) -> Triple {
    return Triple(a: CLongLong(a), b: CLongLong(a) + 1, c: CLongLong(a) + 2)
  }
}

extension NonTrivialReceiver {
  // int NonTrivialReceiver::read() const;
  @unsafe @cxx @implementation
  public func read() -> Int32 { return value }

  // void NonTrivialReceiver::write(int v);
  @unsafe @cxx @implementation
  public mutating func write(_ v: Int32) { value = v }
}
