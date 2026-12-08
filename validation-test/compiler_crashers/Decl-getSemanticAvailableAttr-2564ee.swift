// {"kind":"typecheck","original":"b191dbba","signature":"swift::Decl::getSemanticAvailableAttr(swift::AvailableAttr const*) const","signatureAssert":"Assertion failed: (std::find(conformsTo.begin(), conformsTo.end(), symbol.getProtocol()) != conformsTo.end()), function getTypeForSymbolRange"}
// RUN: not --crash %target-swift-frontend -typecheck %s
protocol a {
  associatedtype b
}
protocol c {
  associatedtype d : a
  class e : c {
    @_specialize(availability : f; where b == e) func g < b : c where b.d.b == <#type#>>()
  }
}
