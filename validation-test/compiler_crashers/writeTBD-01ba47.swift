// {"frontendArgs":["-typecheck","-emit-tbd"],"kind":"custom","signature":"bool llvm::function_ref<bool (llvm::raw_pwrite_stream&)>::callback_fn<swift::writeTBD(swift::ModuleDecl*, llvm::StringRef, llvm::vfs::OutputBackend&, swift::TBDGenOptions const&)::$_0>(long, llvm::raw_pwrite_stream&)","signatureNext":"withOutputPath"}
// RUN: not --crash %target-swift-frontend -typecheck -emit-tbd %s

