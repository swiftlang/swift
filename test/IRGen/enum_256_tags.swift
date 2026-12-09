// RUN: %target-swift-frontend -emit-ir -O -parse-as-library -module-name main %s | %FileCheck %s

// REQUIRES: PTRSIZE=64

// Enums with 256 tag values sit on the boundary where the runtime's tag byte
// count (2) differs from the one fixed layout optimizations give (1). Check
// that each enum's tag accesses use its own layout.

// A generic enum's concrete layout uses the runtime's count.
public enum SinglePayload256<T> {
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

// CHECK-LABEL: define {{.*}} i16 @"$s4main20makeSinglePayload256AA0cD0OyytGyF"()
// CHECK-NEXT: entry:
// CHECK-NEXT: ret i16 201
public func makeSinglePayload256() -> SinglePayload256<Void> {
  return .c200
}

public enum MultiPayload256<T> {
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

// CHECK-LABEL: define {{.*}} { i64, i16 } @"$s4main19makeMultiPayload256AA0cD0OySiGyF"()
// CHECK-NEXT: entry:
// CHECK-NEXT: ret { i64, i16 } { i64 42, i16 3 }
public func makeMultiPayload256() -> MultiPayload256<Int> {
  return .p3(42)
}

// A non-generic single-payload enum with an empty payload uses 1 tag byte.
// Its tag witnesses, and the value witnesses of a generic type containing it,
// must not access a second byte.
public struct EmptyWithDeinit: ~Copyable {
  deinit { print("deinit") }
}

public enum SP: ~Copyable {
  case p(EmptyWithDeinit)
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

public struct GSP<T>: ~Copyable {
  public var e: SP
  public var flag: UInt8
  public var t: T
}

// getEnumTag
// CHECK-LABEL: define internal {{.*}}i32 @"$s4main2SPOwug"(
// CHECK-NOT: i16
// CHECK: load i8, ptr %value
// CHECK-NOT: i16
// CHECK: ret i32

// destructiveInjectEnumTag
// CHECK-LABEL: define internal void @"$s4main2SPOwui"(
// CHECK-NOT: i16
// CHECK: store i8 {{.*}}, ptr %value
// CHECK-NOT: i16
// CHECK: ret void

// GSP<T>'s destroy
// CHECK-LABEL: define internal void @"$s4main3GSPVwxx"(
// CHECK-NOT: i16
// CHECK: [[TAG:%.*]] = load i8, ptr %object
// CHECK-NEXT: icmp eq i8 [[TAG]], 0
// CHECK: ret void

// A non-generic multi-payload enum with address-only payloads uses 1 tag byte,
// and a generic one with the same cases uses 2.
public class C {}

public struct W {
  public weak var o: C?
  public var c: C
}

public enum M {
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

public enum MG<T> {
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

public struct GM<T> {
  public var m: M
  public var flag: UInt8
  public var t: T
}

public struct GMG<T> {
  public var m: MG<W>
  public var flag: UInt8
  public var t: T
}

// GM<T>'s destroy
// CHECK-LABEL: define internal void @"$s4main2GMVwxx"(
// CHECK-NEXT: entry:
// CHECK-NEXT: [[ADDR:%.*]] = getelementptr inbounds{{.*}} i8, ptr %object, i64 16
// CHECK-NEXT: load i8, ptr [[ADDR]]

// GMG<T>'s destroy
// CHECK-LABEL: define internal void @"$s4main3GMGVwxx"(
// CHECK-NEXT: entry:
// CHECK-NEXT: [[ADDR:%.*]] = getelementptr inbounds{{.*}} i8, ptr %object, i64 16
// CHECK-NEXT: load i16, ptr [[ADDR]]
