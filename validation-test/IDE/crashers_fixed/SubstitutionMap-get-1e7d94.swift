// {"kind":"complete","original":"9a9bb4d2","signature":"swift::SubstitutionMap::get(swift::GenericSignature, swift::InFlightSubstitution&)","signatureAssert":"Assertion failed: ((replacement->hasError() || gp->isParameterPack() == replacement->is<PackType>()) && \"replacement for pack parameter must be a pack type\"), function get","signatureNext":"SubstitutionMap::getOverrideSubstitutions"}
// RUN: %target-swift-ide-test -code-completion -batch-code-completion -skip-filecheck -code-completion-diagnostics -source-filename %s
struct a<b> {
  class c {
    func
      h<each d>(i: repeat a<each d>, e: Int)
    class f: c {
      override func h<g>(
        i: <#type#>,
        e:
          #^^#)
    }
  }
}
