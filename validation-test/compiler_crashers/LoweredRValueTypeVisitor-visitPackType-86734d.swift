// {"kind":"emit-silgen","original":"4164216c","primaryIdx":1,"signature":"swift::Lowering::TypeConverter::computeLoweredRValueType(swift::TypeExpansionContext, swift::Lowering::AbstractionPattern, swift::CanType)::LoweredRValueTypeVisitor::visitPackType(swift::CanTypeWrapper<swift::PackType>)","signatureAssert":"Assertion failed: (origType.matchesPack(substType)), function computeLoweredPackType","signatureNext":"Lowering::TypeConverter::getTypeLowering","splits":[42]}
// RUN: %empty-directory(%t)
// RUN: split-file %s %t
// RUN: not --crash %target-swift-frontend -emit-silgen %t/main.swift -primary-file %t/x1.swift
//--- main.swift
enum i<each a> {
  case j(repeat each a)
}
//--- x1.swift
func a<
  each b,
  each c
>(
  d: repeat each b,
  e: repeat each c
) {
}
func h(f: AsyncStream<Int>) async {
  var g = f.makeAsyncIterator()
  if let k = await g.next() {
    if k > 0 {
      i.j()
    }
  }
}
