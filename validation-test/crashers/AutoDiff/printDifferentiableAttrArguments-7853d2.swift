// {"extraArgs":["-experimental-allow-module-with-compiler-errors"],"kind":"emit-silgen","original":"e53a752e","signature":"printDifferentiableAttrArguments(swift::DifferentiableAttr const*, swift::ASTPrinter&, swift::PrintOptions const&, swift::Decl const*, bool)","signatureAssert":"Assertion failed: (original && \"Must resolve original declaration\"), function printDifferentiableAttrArguments","signatureNext":"DeclAttribute::printImpl"}
// RUN: not --crash %target-swift-frontend -emit-silgen -o /dev/null -experimental-allow-module-with-compiler-errors %s
@differentiable() var a
