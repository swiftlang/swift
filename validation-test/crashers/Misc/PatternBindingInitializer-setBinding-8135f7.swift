// {"frontendArgs":["-merge-modules","-emit-module","%t/m.swiftmodule","-module-name","m","-o","%t/merged.swiftmodule"],"kind":"custom","signature":"swift::PatternBindingInitializer::setBinding(swift::PatternBindingDecl*, unsigned int)","signatureAssert":"Assertion failed: (!Binding || Binding == binding && \"Cannot change the binding after the fact\"), function setBinding","signatureNext":"DeclDeserializer::deserializePatternBinding"}
// RUN: %empty-directory(%t)
// RUN: %target-swift-frontend -emit-module -experimental-allow-module-with-compiler-errors -module-name m -o %t/m.swiftmodule %s
// RUN: not --crash %target-swift-frontend -merge-modules -emit-module %t/m.swiftmodule -module-name m -o %t/merged.swiftmodule
actor A {}
deinit {}
