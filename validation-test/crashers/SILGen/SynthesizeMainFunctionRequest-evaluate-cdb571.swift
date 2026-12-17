// {"extraArgs":["-experimental-allow-module-with-compiler-errors"],"kind":"emit-silgen","original":"3fe146dd","signature":"swift::SynthesizeMainFunctionRequest::evaluate(swift::Evaluator&, swift::Decl*) const","signatureAssert":"Assertion failed: (nominal && \"Should have already recognized that the MainType decl \" \"isn't applicable to decls other than NominalTypeDecls\"), function evaluate","signatureNext":"SynthesizeMainFunctionRequest::OutputType"}
// RUN: not --crash %target-swift-frontend -emit-silgen -o /dev/null -experimental-allow-module-with-compiler-errors %s
@main extension <#type#> {
}
