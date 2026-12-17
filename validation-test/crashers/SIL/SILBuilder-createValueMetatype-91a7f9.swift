// {"extraArgs":["-O"],"kind":"emit-sil","signature":"swift::SILBuilder::createValueMetatype(swift::SILLocation, swift::SILType, swift::SILValue)","signatureAssert":"Assertion failed: (Base->getType().isLoweringOf( getTypeExpansionContext(), getModule(), MetatypeTy.castTo<MetatypeType>().getInstanceType()) && \"value_metatype result must be formal metatype of the lowered operand \" \"type\"), function createValueMetatype","signatureNext":"SILCloner::visitValueMetatypeInst"}
// RUN: not --crash %target-swift-frontend -emit-sil -o /dev/null -O %s
protocol a {
  static var b: String {
    get
  }
}
struct c: a {
  static var b: String {
    ""
  }
}
struct d: a {
  static var b: String {
    ""
  }
}
struct e: a {
  static var b: String {
    ""
  }
}
func f<each g: a>(_ h: repeat each g) throws -> Int {
  var i = 0
  for j in repeat each h {
    if i == 100 {
      break
    }
    i = type(of: j).b.count
  }
  return i
}
public func k() throws {
  try f(c(), d(), e())
}
