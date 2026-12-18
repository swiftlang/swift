// rdar://112419328
// RUN: %target-typecheck-verify-swift

protocol View {
  associatedtype Body: View = Never
  @ViewBuilder var body: Body { get }
}

extension View where Body == Never { var body: Never { fatalError() } }

extension Never: View {}

@resultBuilder struct ViewBuilder {
  static func buildExpression<C: View>(_ c: C) -> C { c }
  static func buildBlock<C: View>(_ c: C) -> C { c }
  static func buildIf<C: View>(_ c: C?) -> C? { c }
}

protocol AccessibilityRotorContent {}

struct AccessibilityOptionalRotorContent<C: AccessibilityRotorContent>: AccessibilityRotorContent { init(_ c: C?) {} }

@resultBuilder struct AccessibilityRotorContentBuilder {
  static func buildExpression<C: AccessibilityRotorContent>(_ c: C) -> C { c }
  static func buildBlock<C: AccessibilityRotorContent>(_ c: C) -> some AccessibilityRotorContent { c }
  static func buildIf<C: AccessibilityRotorContent>(_ c: C?) -> some AccessibilityRotorContent { AccessibilityOptionalRotorContent(c) }
}

protocol TableRowContent { associatedtype TableRowValue }

@resultBuilder struct TableRowBuilder<Value> {
  static func buildBlock<C: TableRowContent>(_ c: C) -> C where Value == C.TableRowValue { c }
  static func buildIf<C: TableRowContent>(_ c: C?) -> C? where Value == C.TableRowValue { c }
}

struct VStack<Content>: View { init(@ViewBuilder content: () -> Content) {} }

struct HStack<Content>: View { init(@ViewBuilder content: () -> Content) {} }

struct Text: View { init(_ s: String) {} }

struct ForEach<Data: RandomAccessCollection, ID, Content> {}

extension ForEach where Content: AccessibilityRotorContent {
  init(_ data: Data, id: KeyPath<Data.Element, ID>, @AccessibilityRotorContentBuilder content: @escaping (Data.Element) -> Content) { fatalError() }
}

extension ForEach: View where Content: View {
  init(_ data: Data, id: KeyPath<Data.Element, ID>, @ViewBuilder content: @escaping (Data.Element) -> Content) { fatalError() }
}

extension ForEach where Content: TableRowContent {
  init<V>(_ data: Data, id: KeyPath<Data.Element, ID>, @TableRowBuilder<V> content: @escaping (Data.Element) -> Content) where V == Content.TableRowValue { fatalError() }
}

struct SudokuGrid { func grid() -> [[Int]] { [] } }

struct SudokuGridView: View {
    var sudokuGrid: SudokuGrid
    var body: some View { // expected-error {{failed to produce diagnostic for expression; please submit a bug report}}
        VStack {
            ForEach(sudokuGrid.grid.indices, id: \.self) { row in
                HStack {
                    ForEach(sudokuGrid.grid[row].indices, id: \.self) { col in
                        if let value = sudokuGrid.grid[row][col] {
                            Text(String(value))
                        }
                    }
                }
            }
        }
    }
}
