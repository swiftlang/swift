// RUN: %target-swift-frontend -emit-sil -sil-verify-all -target %target-swift-5.9-abi-triple -primary-file %s -o /dev/null

// Use primary-file mode to emit the synthesized modify accessors below.

// #77187
func take<each T>(_ x: (repeat each T)) {}
func forward<each T>(_ x: (repeat each T)) {
  take(x)
}

// #67916, #85432
protocol RowConvertible {
  associatedtype Elements
  static func make(_ values: Elements) -> Self
}

struct Row<each T: Equatable>: RowConvertible {
  typealias Elements = (repeat each T)
  let elements: Elements

  static func make(_ values: Elements) -> Self {
    Self(elements: values)
  }
}

@resultBuilder
struct RowBuilder {
  static func buildBlock<each T: Equatable>(
    _ values: (repeat each T)
  ) -> Row<repeat each T> {
    Row(elements: values)
  }
}

// #69232
func unzip<each T, each U>(_ pairs: (repeat (each T, each U)))
    -> ((repeat each T), (repeat each U)) {
  ((repeat (each pairs).0), (repeat (each pairs).1))
}

func columns<each T, each U>(_ pairs: (repeat (each T, each U)))
    -> ((repeat each T), (repeat each U)) {
  let local = pairs
  return unzip(local)
}

// #71819
struct Projection<Root, each T> {
  let values: (repeat each T)

  init(_ root: Root, _ paths: (repeat KeyPath<Root, each T>)) {
    values = Self.read(root, paths)
  }

  static func read(_ root: Root, _ paths: (repeat KeyPath<Root, each T>))
      -> (repeat each T) {
    (repeat root[keyPath: each paths])
  }
}

// #75311
func == <each T: Equatable>(_ lhs: (repeat each T), _ rhs: (repeat each T))
    -> Bool {
  for (x, y) in repeat (each lhs, each rhs) {
    if x != y { return false }
  }
  return true
}

func != <each T: Equatable>(_ lhs: (repeat each T), _ rhs: (repeat each T))
    -> Bool {
  !(lhs == rhs)
}

// #78814
struct Option<Value> {
  init<A, B, each T>(raw value: (A, B, repeat each T), tag: Int)
      where Value == (A, B, repeat each T) {}

  init<A, B, each T>(_ value: (A, B, repeat each T))
      where Value == (A, B, repeat each T) {
    self.init(raw: value, tag: 0)
  }
}

// #86444, #86445
struct Batch<each T> {
  let rows: [(repeat each T)]

  func visit(_ body: ((repeat each T)) throws -> Void) rethrows {
    for row in rows {
      try body(row)
    }
  }
}

func visitOne(_ batch: Batch<Bool>, _ body: (Bool) throws -> Void) throws {
  try batch.visit(body)
}

// #78646
struct Converter<each T: BitwiseCopyable, Result> {
  let transform: ((repeat each T)) -> Result

  func convert(_ value: (repeat each T)) -> Result {
    transform(value)
  }
}

// #78671
func tupled<each T, R>(_ body: @escaping (repeat each T) -> R)
    -> ((repeat each T)) -> R {
  { (values: (repeat each T)) -> R in body(repeat each values) }
}

func apply<each T, Last, R>(_ body: @escaping (repeat each T, Last) -> R,
                            to input: (repeat each T, Last)) -> R {
  let adapted: ((repeat each T, Last)) -> R = tupled(body)
  return adapted(input)
}

// #84037
struct Storage<each T> {
  var elements: (repeat each T)

  subscript() -> (repeat each T) {
    get { (repeat each elements) }
    set { elements = newValue }
  }
}

// #85890
struct Table<each T: BitwiseCopyable> {
  var rows: [(Int, columns: (repeat each T))]

  subscript(_ i: Int) -> (Int, columns: (repeat each T)) {
    get { rows[i] }
    set { rows[i] = newValue }
  }
}
