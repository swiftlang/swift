// {"kind":"typecheck","original":"0fd645a5","signature":"swift::rewriting::Symbol::getProtocol() const","signatureAssert":"Assertion failed: (getKind() == Kind::Protocol || getKind() == Kind::AssociatedType || getKind() == Kind::ConcreteConformance), function getProtocol","signatureNext":"getTypeForSymbolRange"}
// RUN: not --crash %target-swift-frontend -typecheck %s
class a < b, c
  class l<b> : a<b, [b]>
    class d : l
      protocol e {
        associatedtype f
        associatedtype g
        associatedtype h : a<f, g>
        protocol i
        : e where h : l < f >=
          func j < k : i where k.h : d
