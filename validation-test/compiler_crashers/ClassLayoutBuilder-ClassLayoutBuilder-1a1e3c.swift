// {"aliases":["(anonymous namespace)::ClassLayoutBuilder::ClassLayoutBuilder(swift::irgen::IRGenModule&, swift::SILType, swift::ReferenceCounting, bool, std::__1::optional<llvm::ArrayRef<swift::SILType>>)","swift::irgen::emitClassResilientInstanceSizeAndAlignMask(swift::irgen::IRGenFunction&, swift::ClassDecl*, llvm::Value*)"],"extraArgs":["-enable-experimental-feature","BuiltinModule"],"kind":"emit-ir","original":"05393b98","signature":"(anonymous namespace)::ClassLayoutBuilder::ClassLayoutBuilder(swift::irgen::IRGenModule&, swift::SILType, swift::ReferenceCounting, bool, std::__1::optional<llvm::ArrayRef<swift::SILType>>)","signatureAssert":"Assertion failed: (theClass), function ClassLayoutBuilder","signatureNext":"ClassTypeInfo::generateLayout"}
// RUN: not --crash %target-swift-frontend -emit-ir -enable-experimental-feature BuiltinModule %s
// REQUIRES: OS=macosx
// REQUIRES: swift_feature_BuiltinModule
import Builtin
class a {
}
func b<c: AnyObject>(d: c, e: Int) -> (c, Builtin.Word, Builtin.BridgeObject) {
  let f = e._builtinWordValue
  let bo = Builtin.castToBridgeObject(d, f)
  let g: c = Builtin.castReferenceFromBridgeObject(bo)
  let bits = Builtin.castBitPatternFromBridgeObject(bo)
  return (g, bits, bo)
}
func h<i: a>(m: i.Type, j: Int, k: Int) -> i {
  let l = j._builtinWordValue
  let n = k._builtinWordValue
  let instance = Builtin.allocWithTailElems_2(m, l, Float.self, n, Builtin.RawPointer.self)
  return instance
}
