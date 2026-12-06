// {"kind":"typecheck","signature":"swift::InferredGenericSignatureRequest::evaluate(swift::Evaluator&, swift::GenericSignatureImpl const*, swift::GenericParamList*, swift::WhereClauseOwner, llvm::SmallVector<swift::Requirement, 2u>, llvm::SmallVector<swift::TypeBase*, 2u>, swift::SourceLoc, swift::ExtensionDecl*, swift::optionset::OptionSet<swift::DefaultRequirementFlags, unsigned char>) const","signatureNext":"InferredGenericSignatureRequest::OutputType"}
// The crash depends on the C++ parser's handling of this input, which ASTGen
// handles differently. Expect it to fail, so that we notice if it crashes again.
// XFAIL: parser_astgen
// RUN: not --crash %target-swift-frontend -typecheck %s
class a< b
  class c< b, p > : a< b >
    protocol d {
      associatedtype e
      associatedtype f where f == (e, Int)
      associatedtype g : a< e >
    }
    protocol h {
      associatedtype i : d
    }
    protocol j {
      associatedtype k : h
      protocol l {
        associatedtype m : j
      }
      n< o : l where k.i.g : c< k.i.e, k>, o.m.k.i.f == k.i.f, k.i.e == String
