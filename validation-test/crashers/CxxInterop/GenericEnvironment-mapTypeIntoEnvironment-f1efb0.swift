// {"extraArgs":["-experimental-allow-module-with-compiler-errors","-cxx-interoperability-mode=default","-emit-clang-header-min-access","internal","-emit-clang-header-path","/dev/null"],"kind":"typecheck","original":"f3ac5c1c","signature":"swift::GenericEnvironment::mapTypeIntoEnvironment(swift::SILModule&, swift::SILType) const","signatureNext":"TypeConverter::getTypeEntry"}
// RUN: not --crash %target-swift-frontend -typecheck -experimental-allow-module-with-compiler-errors -cxx-interoperability-mode=default -emit-clang-header-min-access internal -emit-clang-header-path /dev/null %s
struct a<b, c {  d: c }
protocol e {
  associatedtype f
  associatedtype g
  associatedtype h where h == a<f, g>
}
struct i: e
  struct j
    class k<l {
      struct m<n, o: e {
        enum p { case x(o.h) }
        var r: p
      }
    }
    func q
    ->
      k<i>
    .
      m<j, i>
