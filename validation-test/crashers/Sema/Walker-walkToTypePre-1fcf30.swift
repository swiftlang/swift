// {"extraArgs":["-language-mode","6"],"kind":"typecheck","original":"50c6c8b1","signature":"swift::Type::findIf(llvm::function_ref<bool (swift::Type)>) const::Walker::walkToTypePre(swift::Type)","signatureAssert":"Assertion failed: (isActuallyCanonicalOrNull() && \"Forming a CanType out of a non-canonical type!\"), function CanType","signatureNext":"Traversal::doIt"}
// RUN: not --crash %target-swift-frontend -typecheck -language-mode 6 %s
class a {
  let b: [a] =
    count + .c
    + b.compactMap {
      d
      0
    }
    .count
}
