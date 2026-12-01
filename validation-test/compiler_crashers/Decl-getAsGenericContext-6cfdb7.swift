// {"kind":"typecheck","original":"1cc7347e","signature":"swift::Decl::getAsGenericContext() const"}
// RUN: not --crash %target-swift-frontend -typecheck %s
struct a < b > {
  @_specialize(where b : _Trivial) func c < d where b == [d]>()
}
