// {"kind":"emit-irgen","original":"cdd5f4fe","signature":"swift::irgen::IRBuilder::CreateCallWithoutDbgLoc(llvm::FunctionType*, llvm::Constant*, llvm::ArrayRef<llvm::Value*>, llvm::Twine const&, llvm::MDNode*)","signatureAssert":"Assertion failed: ((Args.size() == FTy->getNumParams() || (FTy->isVarArg() && Args.size() > FTy->getNumParams())) && \"Calling a function with bad signature!\"), function init","signatureNext":"MultiPayloadEnumImplStrategy::consume"}
// RUN: not --crash %target-swift-frontend -emit-irgen %s
struct a<b> {
  struct c {
    var d: Int
  }
}
struct e<g>: ~Copyable {
  let h: Int32
  deinit {
  }
}
enum i<b>: ~Copyable {
  case o(e<b>)
  case j(a<UInt8>.c)
}
class k {
  var l: i<Int>
  init(p: Bool) {
    if p {
      l = .o(e(h: 2))
    } else {
      l = .j(a.c(d: 9))
    }
  }
  func m() -> Int {
    let n: Int
    switch l {
    case let f:
      n = Int()
    }
    return n
  }
}
