// {"kind":"typecheck","signature":"swift::TypeChecker::diagnoseRequirementFailure(swift::CheckGenericArgumentsResult::RequirementFailureInfo const&, swift::SourceLoc, swift::SourceLoc, swift::Type, llvm::ArrayRef<swift::GenericTypeParamType*>, llvm::function_ref<swift::Type (swift::SubstitutableType*)>)","signatureAssert":"Assertion failed: (errorLoc.isValid() && noteLoc.isValid()), function diagnoseRequirementFailure","signatureNext":"TypeChecker::checkIsolatedConformancesInType::IsolatedConformanceInTypeWalker::check"}
// RUN: %empty-directory(%t)
// RUN: split-file %s %t
// RUN: %target-swift-frontend -emit-module -module-name Lib -o %t %t/Lib.swift
// RUN: not --crash %target-swift-frontend -typecheck -I %t %t/main.swift
//--- Lib.swift
public enum Box<Failure: Error> {}
//--- main.swift
import Lib
struct S: @MainActor Error {}
func f(_: Box<S>) {}
