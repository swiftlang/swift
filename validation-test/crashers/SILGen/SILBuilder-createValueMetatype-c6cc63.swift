// {"kind":"emit-silgen","original":"87c0b16a","primaryIdx":1,"signature":"swift::SILBuilder::createValueMetatype(swift::SILLocation, swift::SILType, swift::SILValue)","signatureAssert":"Assertion failed: (Base->getType().isLoweringOf( getTypeExpansionContext(), getModule(), MetatypeTy.castTo<MetatypeType>().getInstanceType()) && \"value_metatype result must be formal metatype of the lowered operand \" \"type\"), function createValueMetatype","signatureNext":"Lowering::SILGenBuilder::createValueMetatype","splits":[73]}
// RUN: %empty-directory(%t)
// RUN: split-file %s %t
// RUN: not --crash %target-swift-frontend -emit-silgen -o /dev/null %t/main.swift -primary-file %t/x1.swift
//--- main.swift
enum j<each a> {
  case k
  case l
  case m
}
struct n<b> {
  var o = 0
}
//--- x1.swift
struct a<b, c> {
  let p: (b) -> c
}
func d<each e, each i>(
  _: repeat each e,
  q: repeat each i
) -> (repeat j<each e, repeat each i>) {
  let f = 0
  let h = a<n<Int>, Int> {
    $0.o
  }
  let g = d(f, h, q: "", 1.0)
  switch g.1 {
  case .k:
    0
  case .l:
    0
  case .m:
    0
  }
}
