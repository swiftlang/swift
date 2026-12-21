// {"kind":"emit-sil","original":"470ba694","signature":"swift::LinearLifetimeChecker::checkValueImpl(swift::SILValue, llvm::ArrayRef<swift::Operand*>, llvm::ArrayRef<swift::Operand*>, bool, std::__1::optional<llvm::function_ref<void (swift::SILBasicBlock*)>>, std::__1::optional<llvm::function_ref<void (swift::Operand*)>>)","signatureNext":"LinearLifetimeChecker::checkValue"}
// RUN: not --crash %target-swift-frontend -emit-sil %s
protocol a {
}
struct b: a {
}
class c {
  func d(m: Int, e: Int) throws {
  }
  func f(l: [a]) throws -> [Int] {
  }
}
async {
  let g = c()
  let l = [b()]
  async let h = g.f(l: l)
  async let i = g.d(m: 3, e: 1)
  let (j, k) = try! await (h, i)
}
