// {"kind":"typecheck","signature":"swift::rewriting::RewriteSystem::processTypeDifference(swift::rewriting::TypeDifference const&, unsigned int, unsigned int, swift::rewriting::RewritePath const&)","signatureNext":"PropertyMap::unifyConcreteTypes"}
// The crash depends on the C++ parser's handling of this input, which ASTGen
// handles differently. Expect it to fail, so that we notice if it crashes again.
// XFAIL: parser_astgen
// RUN: not --crash %target-swift-frontend -typecheck %s
class a<b, c
  class g<c>: a<String, c>
    class d: g<String>
      protocol e {
        associatedtype f
        typealias h
          associatedtype i: g<h>
      }
      protocol j: e {
        associatedtype i: a<String, f>
        protocol k: j where i == d {
          associatedtype l: k
