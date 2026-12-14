// {"kind":"emit-silgen","original":"8f4a7fbe","signature":"swift::ParamDecl::getDefaultValueStringRepresentation(llvm::SmallVectorImpl<char>&) const","signatureAssert":"Assertion failed: (DefaultValueAndFlags.getPointer() && \"default value not provided yet\"), function getDefaultValueStringRepresentation","signatureNext":"PrintAST::printParameterList"}
// RUN: not --crash %target-swift-frontend -emit-silgen %s
class a<b, c> {
  init<d>(
    e: d =
      #isolation
  ) {
  }
}
class f {
}
struct g {
}
class h: a<f, g> {
}
