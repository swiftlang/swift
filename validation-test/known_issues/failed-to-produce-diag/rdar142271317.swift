// rdar://142271317
// RUN: %target-typecheck-verify-swift

protocol View {
  associatedtype Body: View
  @ViewBuilder var body: Body { get }
}

extension View where Body == Never {
  var body: Never { return fatalError() }
}

extension Never: View {
  var body: Never { return fatalError() }
}

@resultBuilder struct ViewBuilder {
  static func buildBlock<Content: View>(_ content: Content) -> Content { content }
  static func buildIf<Content: View>(_ content: Content?) -> Content? { content }
}

protocol AccessibilityRotorContent {}

@resultBuilder struct AccessibilityRotorContentBuilder {
  static func buildBlock<Content: AccessibilityRotorContent>(_ content: Content) -> Content { content }
  static func buildIf<Content: AccessibilityRotorContent>(_ content: Content?) -> Content { fatalError() }
}

@propertyWrapper @dynamicMemberLookup struct Binding<Value> {
  var wrappedValue: Value { get { fatalError() } nonmutating set {} }
  subscript<Subject>(dynamicMember keyPath: WritableKeyPath<Value, Subject>) -> Binding<Subject> { fatalError() }
}

@propertyWrapper struct State<Value> {
  init(wrappedValue value: Value) {}
  var wrappedValue: Value { get { fatalError() } nonmutating set {} }
  var projectedValue: Binding<Value> { fatalError() }
}

struct ForEach<Data: RandomAccessCollection, ID: Hashable, Content> {}

extension ForEach where Content: AccessibilityRotorContent {
  init(_ data: Data, id: KeyPath<Data.Element, ID>, @AccessibilityRotorContentBuilder content: @escaping (Data.Element) -> Content) { fatalError() }
}

extension ForEach: View where Content: View {}

extension ForEach where Content: View {
  init(_ data: Data, id: KeyPath<Data.Element, ID>, @ViewBuilder content: @escaping (Data.Element) -> Content) { fatalError() }
}

struct CGRect: Equatable {
  static var zero: CGRect { CGRect() }
}

struct ZStack<Content: View>: View {
  init(@ViewBuilder content: () -> Content) {}
}

struct FloatingPanel: View {
  var title: String
  @Binding var position: CGRect
  var dockAction: () -> Void
}

struct SymbolsContentView: View {
  @State private var dockedPanels: [String: Bool] = ["Panel 1": true, "Panel 2": true, "Panel 3": true]
  @State private var floatingPanels: [String: CGRect] = [:]

  var body: some View { // expected-error {{failed to produce diagnostic for expression; please submit a bug report}}
    ZStack {
      ForEach(dockedPanels.keys.sorted(), id: \.self) { key in
        if dockedPanels[key] == false {
          FloatingPanel(title: key, position: $floatingPanels[key, default: .zero], dockAction: {
            dockedPanels[key] = true
          })
        }
      }
    }
  }
}
