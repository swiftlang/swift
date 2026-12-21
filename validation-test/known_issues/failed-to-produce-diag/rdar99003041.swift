// rdar://99003041
// RUN: %target-typecheck-verify-swift

protocol View {
  associatedtype Body
  @ViewBuilder var body: Body { get }
}

extension View where Body == Never {
  var body: Never { fatalError() }
}

@resultBuilder struct ViewBuilder {
  static func buildBlock<Content: View>(_ content: Content) -> Content { content }
}

@dynamicMemberLookup struct Binding<Value> {
  subscript<Subject>(dynamicMember keyPath: WritableKeyPath<Value, Subject>) -> Binding<Subject> {
    fatalError()
  }
}

@propertyWrapper struct State<Value> {
  var wrappedValue: Value {
    get { fatalError() }
    nonmutating set {}
  }
  var projectedValue: Binding<Value> { fatalError() }
}

struct List<SelectionValue, Content>: View {
  init<Data: RandomAccessCollection, ID>(_ data: Data, id: KeyPath<Data.Element, ID>, rowContent: @escaping (Data.Element) -> Content) {}
  init<Data: RandomAccessCollection, ID>(_ data: Binding<Data>, id: KeyPath<Data.Element, ID>, rowContent: @escaping (Binding<Data.Element>) -> Content) {}
}

struct Model {}

struct DetailView: View {
  @State var model: Model!

  var body: some View { // expected-error {{failed to produce diagnostic for expression; please submit a bug report}}
    List(model.items, id: \.self) { item in
      item
    }
  }
}
