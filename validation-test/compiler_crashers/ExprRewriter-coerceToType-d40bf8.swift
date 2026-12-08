// {"kind":"typecheck","signature":"(anonymous namespace)::ExprRewriter::coerceToType(swift::Expr*, swift::Type, swift::constraints::ConstraintLocatorBuilder)","signatureNext":"ExprRewriter::visitCopyExpr"}
// RUN: not --crash %target-swift-frontend -typecheck %s
protocol a {
  associatedtype b
  func c () -> b
}
protocol d
: a where b == Self {
  protocol e {
    associatedtype f : d
  }
  class k : d {
c->Self
    struct g < h : e where h.f : k > {
      var
            i : h.f
            func j () {
              copy i
      }
    }
  }
}
