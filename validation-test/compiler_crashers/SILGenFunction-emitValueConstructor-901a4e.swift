// {"kind":"emit-silgen","signature":"swift::Lowering::SILGenFunction::emitValueConstructor(swift::ConstructorDecl*)","signatureAssert":"Assertion failed: (field->getTypeInContext()->getReferenceStorageReferent()->isEqual( field->getParentExecutableInitializer()->getType()) && \"Initialization of field with mismatched type!\"), function emitImplicitValueConstructor","signatureNext":"Lowering::SILGenModule::emitFunctionDefinition"}
// RUN: not --crash %target-swift-frontend -emit-silgen %s
@available(SwiftStdlib 6.0, *)
struct a<each b> {
  var c: Int
  var d: Int
  var e: Int {
    @storageRestrictions(initializes: c)
    init {
    }
    get {
    }
  }
  var f: (repeat each b)
  private var (g, i) = (0, true)
}
@available(SwiftStdlib 6.0, *)
func h() {
  a(
    d: 1,
    e: 5,
    f: 0)
}
