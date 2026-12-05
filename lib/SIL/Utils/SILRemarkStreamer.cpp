//===--- SILRemarkStreamer.cpp --------------------------------------------===//
//
// This source file is part of the Swift.org open source project
//
// Copyright (c) 2014 - 2020 Apple Inc. and the Swift project authors
// Licensed under Apache License v2.0 with Runtime Library Exception
//
// See https://swift.org/LICENSE.txt for license information
// See https://swift.org/CONTRIBUTORS.txt for the list of Swift project authors
//
//===----------------------------------------------------------------------===//

#include "swift/SIL/SILRemarkStreamer.h"
#include "swift/AST/ASTContext.h"
#include "swift/AST/DiagnosticsFrontend.h"
#include "swift/Basic/CASOptions.h"
#include "llvm/IR/LLVMContext.h"

using namespace swift;

SILRemarkStreamer::SILRemarkStreamer(
    std::unique_ptr<llvm::remarks::RemarkStreamer> &&streamer,
    ArrayRef<llvm::raw_ostream *> auxStreams, const ASTContext &Ctx)
    : owner(Owner::SILModule), streamer(std::move(streamer)), context(nullptr),
      auxStreams(auxStreams.begin(), auxStreams.end()), ctx(Ctx) {}

SILRemarkStreamer::~SILRemarkStreamer() {
  // If we still own the underlying LLVM streamer (i.e. it was never handed off
  // to an LLVMContext via intoLLVMContext), release its serializer so that the
  // remark string table is flushed to the end of the remarks file. This also
  // satisfies llvm::remarks::RemarkStreamer's destructor assertion that the
  // serializer has been released before the streamer is destroyed. When owned
  // by an LLVMContext, finalization is instead performed via
  // llvm::finalizeLLVMOptimizationRemarks once backend codegen completes.
  if (streamer)
    streamer->releaseSerializer();
}

llvm::remarks::RemarkStreamer &SILRemarkStreamer::getLLVMStreamer() {
  switch (owner) {
  case Owner::SILModule:
    return *streamer.get();
  case Owner::LLVM:
    return *context->getMainRemarkStreamer();
  }
  return *streamer.get();
}

const llvm::remarks::RemarkStreamer &
SILRemarkStreamer::getLLVMStreamer() const {
  switch (owner) {
  case Owner::SILModule:
    return *streamer.get();
  case Owner::LLVM:
    return *context->getMainRemarkStreamer();
  }
  return *streamer.get();
}

void SILRemarkStreamer::intoLLVMContext(llvm::LLVMContext &Ctx) & {
  assert(owner == Owner::SILModule);
  Ctx.setMainRemarkStreamer(std::move(streamer));
  context = &Ctx;
  owner = Owner::LLVM;
}

std::optional<std::string>
SILRemarkStreamer::getRemarksSectionFilename(StringRef filename,
                                             const ASTContext &Ctx) {
  // FIXME: With compilation caching, the record path is not part of the cache
  // key, so a cached object file would refer to the record of the compilation
  // that stored it. Refer to the record by the CAS ID that the output backend
  // gives it instead, rather than not referring to it (rdar://194326076).
  if (Ctx.CASOpts.EnableCaching)
    return std::nullopt;
  // The remarks section requires an absolute path (or "-" for stdout).
  if (filename == "-")
    return filename.str();
  llvm::SmallString<128> path(filename);
  (void)Ctx.SourceMgr.getFileSystem()->makeAbsolute(path);
  return std::string(path);
}

std::unique_ptr<SILRemarkStreamer>
SILRemarkStreamer::create(SILModule &silModule, llvm::raw_ostream &stream,
                          ArrayRef<llvm::raw_ostream *> auxStreams) {
  StringRef filename = silModule.getOptions().OptRecordFile;
  const auto format = silModule.getOptions().OptRecordFormat;

  auto &diagEngine = silModule.getASTContext().Diags;
  llvm::Expected<std::unique_ptr<llvm::remarks::RemarkSerializer>>
      remarkSerializerOrErr =
          llvm::remarks::createRemarkSerializer(format, stream);
  if (llvm::Error err = remarkSerializerOrErr.takeError()) {
    diagEngine.diagnose(SourceLoc(), diag::error_creating_remark_serializer,
                        toString(std::move(err)));
    return nullptr;
  }

  auto sectionFilename =
      getRemarksSectionFilename(filename, silModule.getASTContext());
  auto mainRS = std::make_unique<llvm::remarks::RemarkStreamer>(
      std::move(*remarkSerializerOrErr),
      sectionFilename ? std::optional<StringRef>(*sectionFilename)
                      : std::nullopt);

  const auto passes = silModule.getOptions().OptRecordPasses;
  if (!passes.empty()) {
    if (llvm::Error err = mainRS->setFilter(passes)) {
      diagEngine.diagnose(SourceLoc(), diag::error_creating_remark_serializer,
                          toString(std::move(err)));
      return nullptr;
    }
  }

  // N.B. We should be able to use std::make_unique here, but I prefer correctly
  // encapsulating the constructor over elegance.
  // Besides, this isn't going to throw an exception.
  return std::unique_ptr<SILRemarkStreamer>(new SILRemarkStreamer(
      std::move(mainRS), auxStreams, silModule.getASTContext()));
}
