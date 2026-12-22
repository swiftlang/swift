// {"frontendArgs":["-typecheck","-emit-tbd"],"kind":"custom","signature":"swift::writeTBDFile(swift::ModuleDecl*, llvm::raw_ostream&, swift::TBDGenOptions const&)","signatureNext":"writeTBD"}
// RUN: not --crash %target-swift-frontend -typecheck -emit-tbd %s

