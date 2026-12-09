// {"kind":"emit-silgen","signature":"swift::Lowering::SILGenFunction::emitFormalEvaluationManagedBeginBorrow(swift::SILLocation, swift::SILValue, swift::Lowering::TypeLowering const&)","signatureAssert":"Assertion failed: (lowering.getLoweredType().getObjectType() == v->getType().getObjectType()), function emitFormalEvaluationManagedBeginBorrow","signatureNext":"Lowering::SILGenFunction::prepareAccessorBaseArgForFormalAccess"}
// RUN: not --crash %target-swift-frontend -emit-silgen %s
protocol a {
}
struct b: a {
}
protocol c {
  associatedtype d
  var e: d {
    get
  }
}
struct f: c {
  var e: some a {
    b()
  }
}
struct g<d> {
}
actor j<h> {
}
@globalActor
struct i<d> {
  static var shared: j<d> {
  }
}
extension g where d == f.d {
  @i<d>
  func k<l>(m: l) async {
  }
}
