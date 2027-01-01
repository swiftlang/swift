// {"kind":"typecheck","original":"e3b53bfa","signature":"(anonymous namespace)::Verifier::verifyChecked(swift::Type)","signatureNext":"Verifier::dispatchVisitPost"}
// RUN: not --crash %target-swift-frontend -typecheck %s
protocol a func b<c>(_: c) -> c func d(e : a) { await _openExistential(e, do : b
