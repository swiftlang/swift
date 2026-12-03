// {"kind":"complete","original":"2ec058b9","signature":"swift::constraints::getConversionBehavior(swift::Type)","signatureNext":"ConformanceCache::checkTransitiveSupertypeConformance"}
// RUN: not --crash %target-swift-ide-test -code-completion -batch-code-completion -skip-filecheck -code-completion-diagnostics -source-filename %s
protocol a: AnyObject class b { weak c : a? class e<d >: b { c: d{ c #^^#
