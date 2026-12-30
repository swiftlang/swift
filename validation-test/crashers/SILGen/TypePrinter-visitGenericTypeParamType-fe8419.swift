// {"kind":"emit-silgen","original":"8a0b842b","signature":"(anonymous namespace)::TypePrinter::visitGenericTypeParamType(swift::GenericTypeParamType*, swift::optionset::OptionSet<swift::NonRecursivePrintOption, unsigned int>)","signatureAssert":"Assertion failed: (Index < Length && \"Invalid index!\"), function operator[]","signatureNext":"PrintAST::printType"}
// RUN: not --crash %target-swift-frontend -emit-silgen -o /dev/null %s
protocol a {
  func b<c>(_: c, _: (c, c) -> Bool) -> Bool
}
struct d<e> {
}
enum f<h> {
  case g
}
func l<each i: a, m>(k: f<d<m>>, n: repeat each i) {
  for j in repeat each n {
    true && j.b(k, ==)
  }
}
