// {"kind":"typecheck","original":"ca1674df","signature":"swift::constraints::GenericArgumentsMismatchFailure::diagnoseAsError()","signatureAssert":"Assertion failed: (isa<To>(Val) && \"cast<Ty>() argument of incompatible type!\"), function cast","signatureNext":"GenericArgumentsMismatch::diagnose"}
// RUN: not --crash %target-swift-frontend -typecheck %s
struct a
  class b<c, t
    class d
      struct e<f, c, g
        struct h<each c {
          v: (repeat (each c)?
        }
        func j<each c >(k: repeat ((each c)? (each c)?
        extension e {
          func l<each m >( _: repeat each m) -> (h<repeat each m> Any
        }
        class n<o
          func p<q >( _ : n<q> w: q ) -> (Int, String?)
          struct r
            let u = e<b<d, a>, d, a>()
            let (x, y) = u.l({
              }
              , {
              }
            let z = n<r>()
            let (i, s) = p(z, w: r())
            j((x.v.1, s
