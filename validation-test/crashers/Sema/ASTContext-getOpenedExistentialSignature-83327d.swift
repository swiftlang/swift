// {"extraArgs":["-language-mode","6"],"kind":"typecheck","original":"d2966ce7","signature":"swift::ASTContext::getOpenedExistentialSignature(swift::Type)","signatureNext":"canOpenExistentialAt"}
// The crash depends on the C++ parser's handling of this input, which ASTGen
// handles differently. Expect it to fail, so that we notice if it crashes again.
// XFAIL: parser_astgen
// RUN: not --crash %target-swift-frontend -typecheck -language-mode 6 %s
protocol a {
  associatedtype b
}
protocol c: a where b: c
  protocol d: a where b: d
    func
      e<f>(f )      0
    {
      if let
        h = g as c & d
      {
        e(h
