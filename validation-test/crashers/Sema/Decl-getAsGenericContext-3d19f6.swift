// {"kind":"typecheck","original":"abaab21e","signature":"swift::Decl::getAsGenericContext() const","signatureAssert":"Assertion failed: (std::find(conformsTo.begin(), conformsTo.end(), symbol.getProtocol()) != conformsTo.end()), function getTypeForSymbolRange"}
// RUN: not --crash %target-swift-frontend -typecheck %s
protocol a {
  associatedtype b
  protocol c {
    associatedtype d : a
    struct e : a {
      struct f : c {
        @_specialize(where g == f) func h < g : c where g.d.b == <#type#>>()
      }
    }
  }
}
