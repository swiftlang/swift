// RUN: %target-run-simple-swift | %FileCheck %s
// RUN: %target-run-simple-swift(-O) | %FileCheck %s
// REQUIRES: executable_test

// Verify that generic code copies and destroys a non-generic address-only
// multi-payload enum with 256 tag values using the enum's own layout.

class C {}

final class D {
  deinit { print("D deinit") }
}

struct W {
  weak var o: C?
  var d: D
}

enum M {
  case p0(W), p1(W), p2(W), p3(W), p4(W), p5(W), p6(W), p7(W)
  case p8(W), p9(W), p10(W), p11(W), p12(W), p13(W), p14(W), p15(W)
  case p16(W), p17(W), p18(W), p19(W), p20(W), p21(W), p22(W), p23(W)
  case p24(W), p25(W), p26(W), p27(W), p28(W), p29(W), p30(W), p31(W)
  case p32(W), p33(W), p34(W), p35(W), p36(W), p37(W), p38(W), p39(W)
  case p40(W), p41(W), p42(W), p43(W), p44(W), p45(W), p46(W), p47(W)
  case p48(W), p49(W), p50(W), p51(W), p52(W), p53(W), p54(W), p55(W)
  case p56(W), p57(W), p58(W), p59(W), p60(W), p61(W), p62(W), p63(W)
  case p64(W), p65(W), p66(W), p67(W), p68(W), p69(W), p70(W), p71(W)
  case p72(W), p73(W), p74(W), p75(W), p76(W), p77(W), p78(W), p79(W)
  case p80(W), p81(W), p82(W), p83(W), p84(W), p85(W), p86(W), p87(W)
  case p88(W), p89(W), p90(W), p91(W), p92(W), p93(W), p94(W), p95(W)
  case p96(W), p97(W), p98(W), p99(W), p100(W), p101(W), p102(W), p103(W)
  case p104(W), p105(W), p106(W), p107(W), p108(W), p109(W), p110(W), p111(W)
  case p112(W), p113(W), p114(W), p115(W), p116(W), p117(W), p118(W), p119(W)
  case p120(W), p121(W), p122(W), p123(W), p124(W), p125(W), p126(W), p127(W)
  case p128(W), p129(W), p130(W), p131(W), p132(W), p133(W), p134(W), p135(W)
  case p136(W), p137(W), p138(W), p139(W), p140(W), p141(W), p142(W), p143(W)
  case p144(W), p145(W), p146(W), p147(W), p148(W), p149(W), p150(W), p151(W)
  case p152(W), p153(W), p154(W), p155(W), p156(W), p157(W), p158(W), p159(W)
  case p160(W), p161(W), p162(W), p163(W), p164(W), p165(W), p166(W), p167(W)
  case p168(W), p169(W), p170(W), p171(W), p172(W), p173(W), p174(W), p175(W)
  case p176(W), p177(W), p178(W), p179(W), p180(W), p181(W), p182(W), p183(W)
  case p184(W), p185(W), p186(W), p187(W), p188(W), p189(W), p190(W), p191(W)
  case p192(W), p193(W), p194(W), p195(W), p196(W), p197(W), p198(W), p199(W)
  case p200(W), p201(W), p202(W), p203(W), p204(W), p205(W), p206(W), p207(W)
  case p208(W), p209(W), p210(W), p211(W), p212(W), p213(W), p214(W), p215(W)
  case p216(W), p217(W), p218(W), p219(W), p220(W), p221(W), p222(W), p223(W)
  case p224(W), p225(W), p226(W), p227(W), p228(W), p229(W), p230(W), p231(W)
  case p232(W), p233(W), p234(W), p235(W), p236(W), p237(W), p238(W), p239(W)
  case p240(W), p241(W), p242(W), p243(W), p244(W), p245(W), p246(W), p247(W)
  case p248(W), p249(W), p250(W), p251(W), p252(W), p253(W), p254(W)
  case empty
}

struct G<T> {
  var m: M
  var flag: UInt8
  var t: T
}

struct GO<T> {
  var m: M??
  var flag: UInt8
  var t: T
}

@inline(never)
@_optimize(none)
func copyIt<X>(_ x: X) -> X {
  let y = x
  return y
}

let c = C()

// CHECK: copy destroyed
// CHECK-NEXT: D deinit
// CHECK-NEXT: original destroyed
do {
  let orig = G<Int>(m: .p3(W(o: c, d: D())), flag: 0xAA, t: 1)
  do {
    var cp: G<Int>? = copyIt(orig)
    cp!.flag = 0
    cp = nil
  }
  print("copy destroyed")
  withExtendedLifetime(orig) {}
}
print("original destroyed")

// M's 1 tag byte has no room for extra inhabitants, so M? needs a tag byte of
// its own. Generic code must agree on where each level of M?? keeps its tag.
func describe(_ m: M??) -> String {
  switch m {
  case nil: return "nil"
  case .some(nil): return "some(nil)"
  case .some(.some(.p3)): return "p3"
  case .some(.some(.empty)): return "empty"
  default: return "other"
  }
}

// CHECK-NEXT: M? adds a tag byte: true
print("M? adds a tag byte: \(MemoryLayout<M?>.size == MemoryLayout<M>.size + 1)")

// CHECK-NEXT: nil -> nil, flag 170
// CHECK-NEXT: some(nil) -> some(nil), flag 170
// CHECK-NEXT: empty -> empty, flag 170
// CHECK-NEXT: p3 -> p3, flag 170
// CHECK-NEXT: D deinit
// CHECK-NEXT: optional copies destroyed
do {
  let values: [M??] = [nil, .some(nil), .some(.some(.empty)),
                       .some(.some(.p3(W(o: c, d: D()))))]
  for v in values {
    let cp = copyIt(GO<Int>(m: v, flag: 0xAA, t: 1))
    print("\(describe(v)) -> \(describe(cp.m)), flag \(cp.flag)")
  }
}
print("optional copies destroyed")
