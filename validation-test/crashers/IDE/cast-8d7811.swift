// {"kind":"complete","original":"e3bc8ac1","signature":"Assertion failed: (isa<To>(Val) && \"cast<Ty>() argument of incompatible type!\"), function cast","signatureAssert":"Assertion failed: (isa<To>(Val) && \"cast<Ty>() argument of incompatible type!\"), function cast"}
// RUN: not --crash %target-swift-ide-test -code-completion -batch-code-completion -skip-filecheck -code-completion-diagnostics -source-filename %s
protocol a {
  associatedtype b
  associatedtype c
}
protocol d: a where c == [b ] {
  struct e<f: d where f.c == f > {> -> f { #^^#
  }
}
