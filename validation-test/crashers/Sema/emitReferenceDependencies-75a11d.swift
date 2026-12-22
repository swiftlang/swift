// {"extraArgs":["-emit-reference-dependencies-path","/dev/null"],"kind":"typecheck","original":"63f9c91f","primaryIdx":0,"signature":"bool llvm::function_ref<bool (swift::fine_grained_dependencies::SourceFileDepGraph&&)>::callback_fn<emitReferenceDependencies(swift::CompilerInstance&, swift::SourceFile*, llvm::StringRef)::$_0>(long, swift::fine_grained_dependencies::SourceFileDepGraph&&)","signatureAssert":"Assertion failed: (loadedGraph.has_value() && \"Should be able to read the exported graph.\"), function verifyReadsWhatIsWritten","signatureNext":"withReferenceDependencies","splits":[0]}
// RUN: %empty-directory(%t)
// RUN: split-file %s %t
// RUN: not --crash %target-swift-frontend -typecheck -emit-reference-dependencies-path /dev/null -primary-file %t/main.swift %t/x1.swift
//--- main.swift
//--- x1.swift
