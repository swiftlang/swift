// {"kind":"typecheck","signature":"swift::PackExpansionType::get(swift::Type, swift::Type)","signatureAssert":"Assertion failed: (!patternType->is<PackExpansionType>()), function get","signatureNext":"TypeTransform::transformPackExpansionType"}
// RUN: not --crash %target-swift-frontend -typecheck %s
typealias b<each c, d, e> = (repeat (each c))
struct f<each c {
  typealias g<each d, e> =
    (repeat b<repeat each c, each d, e>)
  struct h<each d {
    typealias i<each e> = (repeat g<repeat each d, each e>
    class j<c {
      init(_: c)
      protocol k
        class l<c>: j<c>
          func m<e>(o: i<e>) -> (k, some k) {
            let a
            let n =
              l(o)
            return (a,
            n
