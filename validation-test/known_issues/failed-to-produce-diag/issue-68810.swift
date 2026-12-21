// rdar://192707816 (https://github.com/swiftlang/swift/issues/68810)
// RUN: %target-typecheck-verify-swift

protocol View {
  associatedtype Body: View
  @ViewBuilder var body: Body { get }
}
extension Never: View { var body: Never { fatalError() } }

@resultBuilder struct ViewBuilder {
  static func buildBlock<C: View>(_ c: C) -> C { c }
  static func buildBlock<C0: View, C1: View>(_ c0: C0, _ c1: C1) -> Pair<C0, C1> { fatalError() }
}
struct Pair<A, B>: View { var body: Never { fatalError() } }
struct Text: View { init(_ s: String) {}; var body: Never { fatalError() } }
struct List<Content: View>: View { init(@ViewBuilder content: () -> Content) {}; var body: Never { fatalError() } }

protocol Rotor {}
@resultBuilder struct RotorBuilder {
  static func buildExpression<C: Rotor>(_ c: C) -> C { c }
  static func buildBlock<C: Rotor>(_ c: C) -> C { c }
  static func buildBlock<C0: Rotor, C1: Rotor>(_ c0: C0, _ c1: C1) -> C0 { c0 }
}

struct ForEach<Data: RandomAccessCollection, ID: Hashable, Content> {}
extension ForEach: View where Content: View {
  var body: Never { fatalError() }
  init(_ data: Data, id: KeyPath<Data.Element, ID>, @ViewBuilder content: @escaping (Data.Element) -> Content) {}
}
extension ForEach: Rotor where Content: Rotor {
  init(_ data: Data, id: KeyPath<Data.Element, ID>, @RotorBuilder content: @escaping (Data.Element) -> Content) {}
}

struct ContentView: View {
  var data: [String: Int]
  var body: some View { // expected-error {{failed to produce diagnostic for expression; please submit a bug report}}
    List {
      var index = 0
      ForEach(data.sorted(by: <), id: \.key) { key, value in
        Text(key)
        index += 1
      }
    }
  }
}

struct UUID: Hashable {}

struct AnyView {}

@dynamicMemberLookup
struct Binding<Value> {
  subscript<Subject>(dynamicMember keyPath: WritableKeyPath<Value, Subject>) -> Binding<Subject> {
    fatalError()
  }
}

struct SectionConfiguration: Identifiable {
  var id: ID { fatalError() }
}

@resultBuilder
struct ContentBuilder {
  static func buildExpression<Content: View>(_ content: Content) -> Content {
    content
  }

  static func buildBlock<Content>(_ content: Content) -> Content {
    content
  }
}

protocol TableRowContent<TableRowValue> {
  associatedtype TableRowValue: Identifiable
}

@resultBuilder
struct TableRowBuilder<Value> {
  static func buildExpression<Content>(_ content: Content) -> Content where Value == Content.TableRowValue, Content: TableRowContent {
    content
  }

  static func buildBlock<C>(_ content: C) -> C {
    content
  }
}

protocol TabContent<TabValue> {
  associatedtype TabValue: Hashable
}

@resultBuilder
struct TabContentBuilder<TabValue> {
  struct Content<C> {
  }

  static func buildExpression(_ content: some TabContent<TabValue>) -> some TabContent<TabValue> {
    content
  }

  static func buildBlock(_ content: some TabContent<TabValue>) -> some TabContent<TabValue> {
    content
  }
}

extension ForEach where ID == Data.Element.ID, Content: View, Data.Element: Identifiable {
  init(_ data: Data, @ContentBuilder content: @escaping (Data.Element) -> Content) {}
}

extension ForEach {
  init<C>(_ data: Binding<C>, @ContentBuilder content: (Binding<C.Element>) -> Content) where Data == LazyMapSequence<C.Indices, (C.Index, ID)>, C: MutableCollection {}

  init<V>(sections view: V, content: (SectionConfiguration) -> Content) {}
}

extension ForEach where ID == Data.Element.ID, Content: Rotor, Data.Element: Identifiable {
  init(_ data: Data, @RotorBuilder content: @escaping (Data.Element) -> Content) {}
}

extension ForEach: TabContent where Content: TabContent {
  typealias TabValue = Content.TabValue

  init<V>(_ data: Range<Int>, @TabContentBuilder<V?> content: (Int) -> Content) where Content.TabValue == V? {}
}

extension ForEach where ID == Data.Element.ID, Content: TabContent, Data.Element: Identifiable {
  init<V>(_ data: Data, @TabContentBuilder<V> content: @escaping (Data.Element) -> Content) where V == Content.TabValue {}
}

extension ForEach: TableRowContent where Content: TableRowContent {
  typealias TableRowValue = Content.TableRowValue

  init<V>(_ data: Data, @TableRowBuilder<V> content: @escaping (Data.Element) -> Content) where ID == Data.Element.ID, V == Content.TableRowValue, Data.Element: Identifiable {}
}

struct TabView<SelectionValue, Content>: View {
  var body: Never { fatalError() }
}

extension TabView where SelectionValue == Int {
  init(@ContentBuilder content: () -> Content) {}
}

extension TabView {
  init<C>(@TabContentBuilder<Never> content: () -> C) where SelectionValue == Never, Content == TabContentBuilder<Never>.Content<C> {}
}

struct DefaultTabLabel {}

struct Tab<Value, Content, Label> {}

extension Tab: TabContent where Value: Hashable {
  typealias TabValue = Value

  init<S>(_ title: S, systemImage: String, value: Value, content: () -> Content) where Label == DefaultTabLabel {}
}

struct ViewRecord: Identifiable {
  let id: UUID = UUID()
  let name: String
  let systemImage: String
  let makeView: () -> AnyView
}

let allViews: [ViewRecord] = []

struct TabbedContentView: View {
  var body: some View { // expected-error {{failed to produce diagnostic for expression; please submit a bug report}}
    TabView {
      ForEach(allViews) { record in
        Tab(record.name, systemImage: record.systemImage, value: record.id) {
          record.makeView()
        }
      }
    }
  }
}
