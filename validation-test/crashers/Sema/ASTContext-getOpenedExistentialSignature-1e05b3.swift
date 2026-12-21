// {"extraArgs":["-language-mode","6"],"kind":"typecheck","original":"d2966ce7","signature":"swift::ASTContext::getOpenedExistentialSignature(swift::Type)","signatureNext":"canOpenExistentialAt"}
// RUN: not --crash %target-swift-frontend -typecheck -language-mode 6 %s
protocol a {
  associatedtype b
}
protocol c: a where b: c
  protocol d: a where b: d
    func
      e<f>(_: f )      0
    {
      if let
        h = g as c & d
      {
        e(h
