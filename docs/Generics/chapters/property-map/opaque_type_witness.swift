protocol View {
  associatedtype Body: View
  var body: View { get }
}

struct MyView: View {
  var body: some View {...}
}

extension View where Body == MyView.Body {...}
