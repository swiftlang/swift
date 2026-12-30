// {"kind":"emit-silgen","original":"0fa8bb36","primaryIdx":1,"signature":"(anonymous namespace)::SubstFunctionTypePatternVisitor::handleGenericNominalType(swift::Lowering::AbstractionPattern, swift::CanType)","signatureAssert":"Assertion failed: (Val && \"isa<> used on a null pointer\"), function doit","signatureNext":"SubstFunctionTypePatternVisitor","splits":[152]}
// RUN: %empty-directory(%t)
// RUN: split-file %s %t
// RUN: not --crash %target-swift-frontend -emit-silgen -o /dev/null %t/main.swift -primary-file %t/x1.swift
//--- main.swift
class a<each b> {
  init(d: (repeat each b) -> Int)
  func e(_: repeat each b) -> Int
}
class f<each b>: a<repeat each b> {
  func g(h: (Self) -> Int)
}
//--- x1.swift
func c() {
  f { a, b in
    b.count
  }.g {
    $0.e(4, "")
  }
}
