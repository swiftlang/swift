// {"extraArgs":["-O"],"kind":"emit-sil","original":"5ae96487","signature":"swift::LinearLifetimeChecker::checkValueImpl(swift::SILValue, llvm::ArrayRef<swift::Operand*>, llvm::ArrayRef<swift::Operand*>, bool, std::__1::optional<llvm::function_ref<void (swift::SILBasicBlock*)>>, std::__1::optional<llvm::function_ref<void (swift::Operand*)>>)","signatureNext":"LinearLifetimeChecker::checkValue"}
// RUN: %target-swift-frontend -emit-sil -O %s
public
  enum a: ~Copyable
{
  case b
  case c
  case d
}
public func e(f: consuming a, g: Bool) -> Int {
  if g {
    switch consume f {
    case .b:
      break
    case .c:
      break
    case .d:
      break
    }
  }
  return 2
}
