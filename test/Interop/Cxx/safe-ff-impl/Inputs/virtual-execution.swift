import Virtual

func sumSpan(_ p: Span<Cell<CInt>>) -> CInt {
  var sum: CInt = 0
  for i in p.indices { sum += p[i].value }
  return sum
}

extension Shape {
  // virtual int Shape::area(const int *p, int n) const, the key function.
  @cxx @implementation
  public func area(_ p: Span<Cell<CInt>>) -> CInt { sides + sumSpan(p) }

  // virtual void Shape::fill(int *p, int n);
  @cxx(fill) @implementation
  public func fillImpl(_ p: Span<MutableCell<CInt>>) {
    for i in p.indices { p[i].value = sides }
  }

  // virtual int Shape::total(const int *p, int n) const;
  @cxx @implementation
  public func total(_ p: Span<Cell<CInt>>) -> CInt { 1000 + sumSpan(p) }

  // virtual long long Shape::total(const long long *p, int n) const;
  @cxx @implementation
  public func total(_ p: Span<Cell<CLongLong>>) -> CLongLong {
    var sum: CLongLong = 2000
    for i in p.indices { sum += p[i].value }
    return sum
  }

  // int Shape::plain(const int *p, int n) const;
  @cxx @implementation
  public func plain(_ p: Span<Cell<CInt>>) -> CInt { -sumSpan(p) }
}

extension Square {
  // int Square::area(const int *p, int n) const override, the key function.
  @cxx @implementation
  public override func area(_ p: Span<Cell<CInt>>) -> CInt {
    400 + sumSpan(p)
  }

  // void Square::fill(int *p, int n) override;
  @cxx(fill) @implementation
  public override func fillSquare(_ p: Span<MutableCell<CInt>>) {
    for i in p.indices { p[i].value = 4 }
  }

  // int Square::native(const int *p, int n) const override, where
  // Shape::native() is defined in C++.
  @cxx @implementation
  public override func native(_ p: Span<Cell<CInt>>) -> CInt {
    440 + sumSpan(p)
  }

  // virtual int Square::corners(const int *p, int n) const;
  @cxx @implementation
  public func corners(_ p: Span<Cell<CInt>>) -> CInt { 4 * CInt(p.count) }
}

extension Multi {
  // int Multi::fromSecond(const int *p, int n) const override;
  @cxx @implementation
  public func fromSecond(_ p: Span<Cell<CInt>>) -> CInt {
    sides + second + sumSpan(p)
  }
}

extension Concrete {
  // int Concrete::pure(const int *p, int n) const override, the key function.
  @cxx @implementation
  public override func pure(_ p: Span<Cell<CInt>>) -> CInt { 8 + sumSpan(p) }
}

// A Swift caller, which is dispatched like a C++ one.

// int callArea(Shape *shape, const int *p, int n);
@cxx @implementation
public func callArea(
  _ shape: Shape, _ p: UnsafePointer<CInt>, _ n: CInt
) -> CInt {
  unsafe shape.area(p, n)
}

extension Animal {
  // virtual int Animal::sound(const int *p, int n) const, the key function.
  @unsafe @cxx @implementation
  public func sound(_ p: Span<Cell<CInt>>) -> CInt { legs + sumSpan(p) }

  // virtual void Animal::feed(int *p, int n);
  @unsafe @cxx @implementation
  public mutating func feed(_ p: Span<MutableCell<CInt>>) {
    for i in p.indices { p[i].value = legs }
    legs += 1
  }
}

extension Dog {
  // int Dog::sound(const int *p, int n) const override, the key function.
  @unsafe @cxx @implementation
  public func sound(_ p: Span<Cell<CInt>>) -> CInt { 100 + legs + sumSpan(p) }
}

extension Painter {
  // virtual void Painter::paint(int *restrict p, int n), the key function.
  @cxx @implementation
  public func paint(_ p: inout MutableSpan<CInt>) {
    for i in p.indices { p[i] = color }
  }
}
