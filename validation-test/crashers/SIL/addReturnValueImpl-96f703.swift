// {"extraArgs":["-O"],"kind":"emit-sil","original":"e6f6fc80","primaryIdx":1,"signature":"addReturnValueImpl(swift::SILBasicBlock*, swift::SILBasicBlock*, swift::SILValue)","signatureAssert":"Assertion failed: (RetInst->getOperand(0)->getType() == NewRetVal->getType() && \"Mismatched return type\"), function addReturnValueImpl","signatureNext":"for_each3","splits":[161]}
// RUN: %empty-directory(%t)
// RUN: split-file %s %t
// RUN: not --crash %target-swift-frontend -emit-sil -O %t/main.swift -primary-file %t/x1.swift
//--- main.swift
enum l<a, b>: Error {
  case c
}
protocol d {
  associatedtype m
  func n(_: m) -> m
}
protocol o: d {
  func p<b>(_: b, q: m) throws(l<m, b>) -> m
}
class r {
}
//--- x1.swift
struct a<b, c>: o {
  func n(_ d: c) -> c {
    d
  }
  func p<e>(_: e, q f: c) -> c {
    f
  }
}
@_specialize(where g == String, h == a<Int, Int>)
func i<g, h: o>(
  j: g,
  n: h,
  k: r,
  f: h.m
) throws(l<h.m, g>) -> r {
  try n.p(j, q: f)
  return k
}
