// {"kind":"emit-irgen","signature":"swift::irgen::IRBuilder::CreateCallOrInvoke(swift::irgen::FunctionPointer const&, llvm::ArrayRef<llvm::Value*>, llvm::BasicBlock*, llvm::BasicBlock*)","signatureAssert":"Assertion failed: ((Args.size() == FTy->getNumParams() || (FTy->isVarArg() && Args.size() > FTy->getNumParams())) && \"Calling a function with bad signature!\"), function init","signatureNext":"IRBuilder::CreateCall"}
// RUN: not --crash %target-swift-frontend -emit-irgen %s
struct a<b, c, d>: CustomStringConvertible {
  let e: b
  let f: c
  let g: d
  var description: String {
    ""
  }
}
func h<i>(_ j: i) -> some CustomStringConvertible {
  a(e: j, f: 0, g: 0)
}
struct k<l> {
  let j: l
  init(m: l) {
    j = m
  }
  func n<o>(p: (l.Type) -> o) {
  }
}
func q<i>(j: i) {
  k(m: h(j))
    .n {
      $0
    }
}
