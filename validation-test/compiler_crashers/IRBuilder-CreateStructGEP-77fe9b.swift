// {"kind":"emit-irgen","signature":"swift::irgen::IRBuilder::CreateStructGEP(swift::irgen::Address, unsigned int, swift::irgen::Size, llvm::Twine const&)","signatureAssert":"Assertion failed: (N < NumContainedTys && \"Element number out of range!\"), function getElementType","signatureNext":"ElementLayout::project"}
// RUN: not --crash %target-swift-frontend -emit-irgen %s
struct c: Error {
  let k: Int
}
struct d {
  static func e(a: Any, b: Any) -> some Error {
    c(k: 3)
  }
  func f<j>(g: j) -> Error {
    let l: (Any, Any) -> _ = d.e
    let h: (Int, Int) -> _ = l
    let i = h(1, 2)
    return i
  }
}
