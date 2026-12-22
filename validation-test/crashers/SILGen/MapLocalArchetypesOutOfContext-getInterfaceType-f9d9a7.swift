// {"kind":"emit-silgen","original":"69f722dc","signature":"swift::MapLocalArchetypesOutOfContext::getInterfaceType(swift::Type, swift::GenericEnvironment*) const","signatureNext":"MapLocalArchetypesOutOfContext"}
// RUN: not --crash %target-swift-frontend -emit-silgen -o /dev/null %s
class a<b> {
  func c<d>(e: (b) -> d) {
  }
}
protocol f: a<Self.g> {
  associatedtype g
}
func h() {
  let i: f
  i.c { j in
  }
}
