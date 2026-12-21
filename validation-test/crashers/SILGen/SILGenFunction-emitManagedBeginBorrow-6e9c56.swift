// {"extraArgs":["-default-isolation","MainActor"],"kind":"emit-silgen","original":"d7468c62","signature":"swift::Lowering::SILGenFunction::emitManagedBeginBorrow(swift::SILLocation, swift::SILValue, swift::Lowering::TypeLowering const&)","signatureAssert":"Assertion failed: (lowering.getLoweredType().getObjectType() == v->getType().getObjectType()), function emitManagedBeginBorrow","signatureNext":"Lowering::SILGenFunction::emitDeallocatingClassDestructor"}
// RUN: not --crash %target-swift-frontend -emit-silgen -default-isolation MainActor %s
protocol a {
}
struct b: a {
}
protocol e {
  associatedtype c
  var f: c {
    get
  }
}
struct g: e {
  var f: some a {
    b()
  }
}
struct h<c, i, d> where c == g.c, i == c, d == c {
  class j {
  }
}
