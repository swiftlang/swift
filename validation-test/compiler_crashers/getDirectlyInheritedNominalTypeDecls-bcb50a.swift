// {"frontendArgs":["-emit-ir","-module-name","Lib","%t/Lib.swiftmodule"],"kind":"custom","signature":"swift::getDirectlyInheritedNominalTypeDecls(llvm::PointerUnion<swift::TypeDecl const*, swift::ExtensionDecl const*>, swift::InvertibleProtocolSet&, bool&)","signatureAssert":"Assertion failed: (!protoDecl->wasDeserialized() && \"Use getInheritedProtocols()\"), function getDirectlyInheritedNominalTypeDecls","signatureNext":"AlwaysEmitMetadataConformanceCollector::walkToDeclPre"}
// RUN: %empty-directory(%t)
// RUN: %target-swift-frontend -emit-module -module-name Lib -DLIB -o %t/Lib.swiftmodule %s
// RUN: not --crash %target-swift-frontend -emit-ir -module-name Lib %t/Lib.swiftmodule %s
#if LIB
  public protocol P {
  }
#endif
