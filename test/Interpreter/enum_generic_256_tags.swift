// RUN: %target-run-simple-swift | %FileCheck %s
// RUN: %target-run-simple-swift(-O) | %FileCheck %s
// REQUIRES: executable_test

// Verify that generic enums with 256 tag values agree on layout and extra
// inhabitants between IRGen's concrete layout and the runtime metadata.

@inline(never)
@_optimize(none)
func genericSize<T>(_: T.Type) -> Int {
  return MemoryLayout<T>.size
}

@inline(never)
@_optimize(none)
func genericAssign<T>(_ dst: inout T, _ src: T) {
  dst = src
}

@inline(never)
@_optimize(none)
func genericDescribe<T>(_ x: T) -> String {
  return String(describing: x)
}

enum SinglePayload256<T> {
  case p(T)
  case c0, c1, c2, c3, c4, c5, c6, c7, c8, c9, c10, c11, c12, c13, c14, c15
  case c16, c17, c18, c19, c20, c21, c22, c23, c24, c25, c26, c27, c28, c29, c30, c31
  case c32, c33, c34, c35, c36, c37, c38, c39, c40, c41, c42, c43, c44, c45, c46, c47
  case c48, c49, c50, c51, c52, c53, c54, c55, c56, c57, c58, c59, c60, c61, c62, c63
  case c64, c65, c66, c67, c68, c69, c70, c71, c72, c73, c74, c75, c76, c77, c78, c79
  case c80, c81, c82, c83, c84, c85, c86, c87, c88, c89, c90, c91, c92, c93, c94, c95
  case c96, c97, c98, c99, c100, c101, c102, c103, c104, c105, c106, c107, c108, c109, c110, c111
  case c112, c113, c114, c115, c116, c117, c118, c119, c120, c121, c122, c123, c124, c125, c126, c127
  case c128, c129, c130, c131, c132, c133, c134, c135, c136, c137, c138, c139, c140, c141, c142, c143
  case c144, c145, c146, c147, c148, c149, c150, c151, c152, c153, c154, c155, c156, c157, c158, c159
  case c160, c161, c162, c163, c164, c165, c166, c167, c168, c169, c170, c171, c172, c173, c174, c175
  case c176, c177, c178, c179, c180, c181, c182, c183, c184, c185, c186, c187, c188, c189, c190, c191
  case c192, c193, c194, c195, c196, c197, c198, c199, c200, c201, c202, c203, c204, c205, c206, c207
  case c208, c209, c210, c211, c212, c213, c214, c215, c216, c217, c218, c219, c220, c221, c222, c223
  case c224, c225, c226, c227, c228, c229, c230, c231, c232, c233, c234, c235, c236, c237, c238, c239
  case c240, c241, c242, c243, c244, c245, c246, c247, c248, c249, c250, c251, c252, c253, c254
}

enum SinglePayload255<T> {
  case p(T)
  case c0, c1, c2, c3, c4, c5, c6, c7, c8, c9, c10, c11, c12, c13, c14, c15
  case c16, c17, c18, c19, c20, c21, c22, c23, c24, c25, c26, c27, c28, c29, c30, c31
  case c32, c33, c34, c35, c36, c37, c38, c39, c40, c41, c42, c43, c44, c45, c46, c47
  case c48, c49, c50, c51, c52, c53, c54, c55, c56, c57, c58, c59, c60, c61, c62, c63
  case c64, c65, c66, c67, c68, c69, c70, c71, c72, c73, c74, c75, c76, c77, c78, c79
  case c80, c81, c82, c83, c84, c85, c86, c87, c88, c89, c90, c91, c92, c93, c94, c95
  case c96, c97, c98, c99, c100, c101, c102, c103, c104, c105, c106, c107, c108, c109, c110, c111
  case c112, c113, c114, c115, c116, c117, c118, c119, c120, c121, c122, c123, c124, c125, c126, c127
  case c128, c129, c130, c131, c132, c133, c134, c135, c136, c137, c138, c139, c140, c141, c142, c143
  case c144, c145, c146, c147, c148, c149, c150, c151, c152, c153, c154, c155, c156, c157, c158, c159
  case c160, c161, c162, c163, c164, c165, c166, c167, c168, c169, c170, c171, c172, c173, c174, c175
  case c176, c177, c178, c179, c180, c181, c182, c183, c184, c185, c186, c187, c188, c189, c190, c191
  case c192, c193, c194, c195, c196, c197, c198, c199, c200, c201, c202, c203, c204, c205, c206, c207
  case c208, c209, c210, c211, c212, c213, c214, c215, c216, c217, c218, c219, c220, c221, c222, c223
  case c224, c225, c226, c227, c228, c229, c230, c231, c232, c233, c234, c235, c236, c237, c238, c239
  case c240, c241, c242, c243, c244, c245, c246, c247, c248, c249, c250, c251, c252, c253
}

enum MultiPayload255Plus1<T> {
  case p0(T), p1(T), p2(T), p3(T), p4(T), p5(T), p6(T), p7(T)
  case p8(T), p9(T), p10(T), p11(T), p12(T), p13(T), p14(T), p15(T)
  case p16(T), p17(T), p18(T), p19(T), p20(T), p21(T), p22(T), p23(T)
  case p24(T), p25(T), p26(T), p27(T), p28(T), p29(T), p30(T), p31(T)
  case p32(T), p33(T), p34(T), p35(T), p36(T), p37(T), p38(T), p39(T)
  case p40(T), p41(T), p42(T), p43(T), p44(T), p45(T), p46(T), p47(T)
  case p48(T), p49(T), p50(T), p51(T), p52(T), p53(T), p54(T), p55(T)
  case p56(T), p57(T), p58(T), p59(T), p60(T), p61(T), p62(T), p63(T)
  case p64(T), p65(T), p66(T), p67(T), p68(T), p69(T), p70(T), p71(T)
  case p72(T), p73(T), p74(T), p75(T), p76(T), p77(T), p78(T), p79(T)
  case p80(T), p81(T), p82(T), p83(T), p84(T), p85(T), p86(T), p87(T)
  case p88(T), p89(T), p90(T), p91(T), p92(T), p93(T), p94(T), p95(T)
  case p96(T), p97(T), p98(T), p99(T), p100(T), p101(T), p102(T), p103(T)
  case p104(T), p105(T), p106(T), p107(T), p108(T), p109(T), p110(T), p111(T)
  case p112(T), p113(T), p114(T), p115(T), p116(T), p117(T), p118(T), p119(T)
  case p120(T), p121(T), p122(T), p123(T), p124(T), p125(T), p126(T), p127(T)
  case p128(T), p129(T), p130(T), p131(T), p132(T), p133(T), p134(T), p135(T)
  case p136(T), p137(T), p138(T), p139(T), p140(T), p141(T), p142(T), p143(T)
  case p144(T), p145(T), p146(T), p147(T), p148(T), p149(T), p150(T), p151(T)
  case p152(T), p153(T), p154(T), p155(T), p156(T), p157(T), p158(T), p159(T)
  case p160(T), p161(T), p162(T), p163(T), p164(T), p165(T), p166(T), p167(T)
  case p168(T), p169(T), p170(T), p171(T), p172(T), p173(T), p174(T), p175(T)
  case p176(T), p177(T), p178(T), p179(T), p180(T), p181(T), p182(T), p183(T)
  case p184(T), p185(T), p186(T), p187(T), p188(T), p189(T), p190(T), p191(T)
  case p192(T), p193(T), p194(T), p195(T), p196(T), p197(T), p198(T), p199(T)
  case p200(T), p201(T), p202(T), p203(T), p204(T), p205(T), p206(T), p207(T)
  case p208(T), p209(T), p210(T), p211(T), p212(T), p213(T), p214(T), p215(T)
  case p216(T), p217(T), p218(T), p219(T), p220(T), p221(T), p222(T), p223(T)
  case p224(T), p225(T), p226(T), p227(T), p228(T), p229(T), p230(T), p231(T)
  case p232(T), p233(T), p234(T), p235(T), p236(T), p237(T), p238(T), p239(T)
  case p240(T), p241(T), p242(T), p243(T), p244(T), p245(T), p246(T), p247(T)
  case p248(T), p249(T), p250(T), p251(T), p252(T), p253(T), p254(T)
  case empty
}

enum MultiPayload2Plus254<T> {
  case p0(T), p1(T)
  case c0, c1, c2, c3, c4, c5, c6, c7, c8, c9, c10, c11, c12, c13, c14, c15
  case c16, c17, c18, c19, c20, c21, c22, c23, c24, c25, c26, c27, c28, c29, c30, c31
  case c32, c33, c34, c35, c36, c37, c38, c39, c40, c41, c42, c43, c44, c45, c46, c47
  case c48, c49, c50, c51, c52, c53, c54, c55, c56, c57, c58, c59, c60, c61, c62, c63
  case c64, c65, c66, c67, c68, c69, c70, c71, c72, c73, c74, c75, c76, c77, c78, c79
  case c80, c81, c82, c83, c84, c85, c86, c87, c88, c89, c90, c91, c92, c93, c94, c95
  case c96, c97, c98, c99, c100, c101, c102, c103, c104, c105, c106, c107, c108, c109, c110, c111
  case c112, c113, c114, c115, c116, c117, c118, c119, c120, c121, c122, c123, c124, c125, c126, c127
  case c128, c129, c130, c131, c132, c133, c134, c135, c136, c137, c138, c139, c140, c141, c142, c143
  case c144, c145, c146, c147, c148, c149, c150, c151, c152, c153, c154, c155, c156, c157, c158, c159
  case c160, c161, c162, c163, c164, c165, c166, c167, c168, c169, c170, c171, c172, c173, c174, c175
  case c176, c177, c178, c179, c180, c181, c182, c183, c184, c185, c186, c187, c188, c189, c190, c191
  case c192, c193, c194, c195, c196, c197, c198, c199, c200, c201, c202, c203, c204, c205, c206, c207
  case c208, c209, c210, c211, c212, c213, c214, c215, c216, c217, c218, c219, c220, c221, c222, c223
  case c224, c225, c226, c227, c228, c229, c230, c231, c232, c233, c234, c235, c236, c237, c238, c239
  case c240, c241, c242, c243, c244, c245, c246, c247, c248, c249, c250, c251, c252, c253
}

struct WithFlag<E> {
  var e: E
  var flag: UInt8
}

// CHECK-LABEL: SinglePayload256<Void>:
// CHECK-NEXT:   concrete size: 2
// CHECK-NEXT:   generic size: 2
// CHECK-NEXT:   concrete Optional size: 3
// CHECK-NEXT:   generic Optional size: 3
// CHECK-NEXT:   flag after generic assign: 170
// CHECK-NEXT:   value after generic assign: c200
do {
  var s = WithFlag<SinglePayload256<Void>>(e: .c0, flag: 0xAA)
  genericAssign(&s.e, .c200)
  print("SinglePayload256<Void>:")
  print("  concrete size: \(MemoryLayout<SinglePayload256<Void>>.size)")
  print("  generic size: \(genericSize(SinglePayload256<Void>.self))")
  print("  concrete Optional size: \(MemoryLayout<SinglePayload256<Void>?>.size)")
  print("  generic Optional size: \(genericSize(SinglePayload256<Void>?.self))")
  print("  flag after generic assign: \(s.flag)")
  print("  value after generic assign: \(genericDescribe(s.e))")
}

// CHECK-LABEL: SinglePayload255<Void>:
// CHECK-NEXT:   concrete size: 1
// CHECK-NEXT:   generic size: 1
// CHECK-NEXT:   flag after generic assign: 170
// CHECK-NEXT:   value after generic assign: c200
do {
  var s = WithFlag<SinglePayload255<Void>>(e: .c0, flag: 0xAA)
  genericAssign(&s.e, .c200)
  print("SinglePayload255<Void>:")
  print("  concrete size: \(MemoryLayout<SinglePayload255<Void>>.size)")
  print("  generic size: \(genericSize(SinglePayload255<Void>.self))")
  print("  flag after generic assign: \(s.flag)")
  print("  value after generic assign: \(genericDescribe(s.e))")
}

// CHECK-LABEL: MultiPayload255Plus1<Int64>:
// CHECK-NEXT:   concrete size: 10
// CHECK-NEXT:   generic size: 10
// CHECK-NEXT:   concrete Optional size: 10
// CHECK-NEXT:   generic Optional size: 10
// CHECK-NEXT:   flag after generic assign: 170
// CHECK-NEXT:   value after generic assign: p3(42)
do {
  var s = WithFlag<MultiPayload255Plus1<Int64>>(e: .p0(0), flag: 0xAA)
  genericAssign(&s.e, .p3(42))
  print("MultiPayload255Plus1<Int64>:")
  print("  concrete size: \(MemoryLayout<MultiPayload255Plus1<Int64>>.size)")
  print("  generic size: \(genericSize(MultiPayload255Plus1<Int64>.self))")
  print("  concrete Optional size: \(MemoryLayout<MultiPayload255Plus1<Int64>?>.size)")
  print("  generic Optional size: \(genericSize(MultiPayload255Plus1<Int64>?.self))")
  print("  flag after generic assign: \(s.flag)")
  print("  value after generic assign: \(genericDescribe(s.e))")
}

// CHECK-LABEL: MultiPayload2Plus254<Void>:
// CHECK-NEXT:   concrete size: 2
// CHECK-NEXT:   generic size: 2
// CHECK-NEXT:   concrete Optional size: 2
// CHECK-NEXT:   generic Optional size: 2
// CHECK-NEXT:   flag after generic assign: 170
// CHECK-NEXT:   value after generic assign: c7
do {
  var s = WithFlag<MultiPayload2Plus254<Void>>(e: .c0, flag: 0xAA)
  genericAssign(&s.e, .c7)
  print("MultiPayload2Plus254<Void>:")
  print("  concrete size: \(MemoryLayout<MultiPayload2Plus254<Void>>.size)")
  print("  generic size: \(genericSize(MultiPayload2Plus254<Void>.self))")
  print("  concrete Optional size: \(MemoryLayout<MultiPayload2Plus254<Void>?>.size)")
  print("  generic Optional size: \(genericSize(MultiPayload2Plus254<Void>?.self))")
  print("  flag after generic assign: \(s.flag)")
  print("  value after generic assign: \(genericDescribe(s.e))")
}
