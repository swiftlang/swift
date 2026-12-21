// {"kind":"typecheck","signature":"swift::GenericSignature::verify(llvm::ArrayRef<swift::Requirement>) const","signatureNext":"DeclChecker::visit"}
// RUN: not --crash %target-swift-frontend -typecheck %s
protocol a {
  associatedtype b where Self : a protocol a
