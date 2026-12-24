//===--- DiagnosticBridge.cpp - Diagnostic Bridge to swift-syntax ---------===//
//
// This source file is part of the Swift.org open source project
//
// Copyright (c) 2014 - 2017 Apple Inc. and the Swift project authors
// Licensed under Apache License v2.0 with Runtime Library Exception
//
// See https://swift.org/LICENSE.txt for license information
// See https://swift.org/CONTRIBUTORS.txt for the list of Swift project authors
//
//===----------------------------------------------------------------------===//
//
//  This file implements the DiagnosticBridge class.
//
//===----------------------------------------------------------------------===//

#include "swift/AST/DiagnosticBridge.h"
#include "swift/AST/ASTBridging.h"
#include "swift/AST/DiagnosticConsumer.h"
#include "swift/AST/DiagnosticEngine.h"
#include "swift/Basic/SourceManager.h"
#include "swift/Bridging/ASTGen.h"
#include "llvm/ADT/ArrayRef.h"
#include "llvm/ADT/ScopeExit.h"
#include "llvm/Support/raw_ostream.h"

using namespace swift;

#if SWIFT_BUILD_SWIFT_SYNTAX

/// Enqueue a diagnostic with ASTGen's diagnostic rendering.
void DiagnosticBridge::addQueueDiagnostic(const DiagnosticInfo &info,
                                          SourceManager &SM) {
  llvm::SmallString<256> text;
  {
    llvm::raw_svector_ostream out(text);
    DiagnosticEngine::formatDiagnosticText(out, info.FormatString,
                                           info.FormatArgs);
  }

  SmallVector<BridgedDiagnosticCategoryEntry, 4> bridgedDiagGroupChain;
  for (const auto &entry : info.CategoryChain) {
    bridgedDiagGroupChain.push_back(
        {BridgedStringRef(entry.Name),
         BridgedStringRef(StringRef(entry.DocumentationURL))});
  }

  SmallVector<BridgedSuppression, 2> suppressions;
  for (const auto &suppression : info.Suppressions) {
    suppressions.push_back(BridgedSuppression{ bridged(suppression.kind), suppression.range });
  }
  
  SmallVector<BridgedFixIt, 2> fixIts;
  for (const auto &fixIt : info.FixIts) {
    fixIts.push_back(BridgedFixIt{ fixIt.getRange(), fixIt.getText() });
  }

  StringRef diagnosticID = DiagnosticEngine::diagnosticIDStringFor(info.ID);

  swift_ASTGen_addQueuedDiagnostic(
      queuedDiagnostics, perFrontendState,
      text.str(),
      info.Kind, info.Loc,
      diagnosticID,
      bridgedDiagGroupChain.data(), bridgedDiagGroupChain.size(),
      info.Ranges.data(), info.Ranges.size(),
      llvm::ArrayRef<BridgedSuppression>(suppressions),
      llvm::ArrayRef<BridgedFixIt>(fixIts));

  // TODO: A better way to do this would be to pass the notes as an
  // argument to `swift_ASTGen_addQueuedDiagnostic` but that requires
  // bridging of `Note` structure and new serialization.
  for (auto *childNote : info.ChildDiagnosticInfo) {
    if (childNote->Loc.isValid())
      queueBuffer(SM, SM.findBufferContainingLoc(childNote->Loc));
    addQueueDiagnostic(*childNote, SM);
  }
}

void DiagnosticBridge::emitDiagnosticWithoutLocation(
    const DiagnosticInfo &info, llvm::raw_ostream &out, bool forceColors) {
  ASSERT(queuedDiagnostics == nullptr);

  // If we didn't have per-frontend state before, create it now.
  if (!perFrontendState) {
    perFrontendState = swift_ASTGen_createPerFrontendDiagnosticState();
  }

  llvm::SmallString<256> text;
  {
    llvm::raw_svector_ostream out(text);
    DiagnosticEngine::formatDiagnosticText(out, info.FormatString,
                                           info.FormatArgs);
  }

  SmallVector<BridgedDiagnosticCategoryEntry, 4> bridgedDiagGroupChain;
  for (const auto &entry : info.CategoryChain) {
    bridgedDiagGroupChain.push_back(
        {BridgedStringRef(entry.Name),
         BridgedStringRef(StringRef(entry.DocumentationURL))});
  }

  BridgedStringRef bridgedRenderedString{nullptr, 0};
  swift_ASTGen_renderSingleDiagnostic(
      perFrontendState, text.str(), info.Kind,
      bridgedDiagGroupChain.data(), bridgedDiagGroupChain.size(),
      forceColors ? 1 : 0,
      &bridgedRenderedString);

  auto renderedString = bridgedRenderedString.unbridged();
  if (renderedString.data()) {
    out << "<unknown>:0: ";
    out.write(renderedString.data(), renderedString.size());
    swift_ASTGen_freeBridgedString(renderedString);
    out << "\n";
  }
}

void DiagnosticBridge::enqueueDiagnostic(SourceManager &SM,
                                         const DiagnosticInfo &Info,
                                         std::optional<unsigned> innermostBufferID) {
  // If we didn't have per-frontend state before, create it now.
  if (!perFrontendState) {
    perFrontendState = swift_ASTGen_createPerFrontendDiagnosticState();
  }

  // If there are no enqueued diagnostics, or we have hit a non-note
  // diagnostic, flush any enqueued diagnostics and start fresh.
  if (!queuedDiagnostics)
    queuedDiagnostics = swift_ASTGen_createQueuedDiagnostics();

  // A diagnostic without a source location has no buffer to queue;
  // addQueueDiagnostic records it without a location, which is how it reaches
  // the serialized log.
  if (innermostBufferID)
    queueBuffer(SM, *innermostBufferID);

  addQueueDiagnostic(Info, SM);
}

llvm::Expected<std::string>
DiagnosticBridge::takeQueuedDiagnosticsAsSARIF(StringRef compilerVersion) {
  // The queue is consumed whether or not rendering succeeds, so release it on
  // every path out of here; the destructor asserts nothing is left unflushed.
  llvm::scope_exit consumeQueue([&] { clearQueuedDiagnostics(); });

#if !SWIFT_BUILD_SARIF
  return llvm::createStringError(
      llvm::inconvertibleErrorCode(),
      "this compiler was built without SARIF support");
#else
  BridgedStringRef bridgedOutput{nullptr, 0};
  BridgedStringRef bridgedError{nullptr, 0};

  const bool result = swift_ASTGen_renderQueuedDiagnosticsAsSARIF(
      queuedDiagnostics, compilerVersion, &bridgedOutput, &bridgedError);

  if (!result) {
    std::string errorMessage;

    if (auto error = bridgedError.unbridged(); error.data()) {
      errorMessage = error.str();
      swift_ASTGen_freeBridgedString(error);
    } else {
      errorMessage = "could not serialize SARIF diagnostics";
    }

    return llvm::createStringError(llvm::inconvertibleErrorCode(),
                                   errorMessage);
  }

  std::string output;
  auto rendered = bridgedOutput.unbridged();
  if (rendered.data()) {
    output = rendered.str();
    swift_ASTGen_freeBridgedString(rendered);
  }
  return output;
#endif
}

void DiagnosticBridge::clearQueuedDiagnostics() {
  if (!queuedDiagnostics)
    return;

  swift_ASTGen_destroyQueuedDiagnostics(queuedDiagnostics);
  queuedDiagnostics = nullptr;
  queuedBuffers.clear();
}

void DiagnosticBridge::flush(llvm::raw_ostream &OS, bool includeTrailingBreak,
                             bool forceColors) {
  if (!queuedDiagnostics)
    return;

  BridgedStringRef bridgedRenderedString{nullptr, 0};
  swift_ASTGen_renderQueuedDiagnostics(queuedDiagnostics, /*contextSize=*/2,
                                       forceColors ? 1 : 0,
                                       &bridgedRenderedString);
  auto renderedString = bridgedRenderedString.unbridged();
  if (renderedString.data()) {
    OS.write(renderedString.data(), renderedString.size());
    swift_ASTGen_freeBridgedString(renderedString);
  }
  clearQueuedDiagnostics();

  if (includeTrailingBreak)
    OS << "\n";
}

void DiagnosticBridge::printCategoryFootnotes(llvm::raw_ostream &os,
                                              bool forceColors) {
  if (!perFrontendState)
    return;

  BridgedStringRef bridgedRenderedString{nullptr, 0};
  swift_ASTGen_renderCategoryFootnotes(
      perFrontendState, forceColors ? 1 : 0, &bridgedRenderedString);

  auto renderedString = bridgedRenderedString.unbridged();
  if (auto renderedData = renderedString.data()) {
    os.write(renderedData, renderedString.size());
    swift_ASTGen_freeBridgedString(renderedString);
  }
}

void *DiagnosticBridge::getSourceFileSyntax(SourceManager &sourceMgr,
                                            unsigned bufferID,
                                            StringRef displayName) {
  auto known = sourceFileSyntax.find({&sourceMgr, bufferID});
  if (known != sourceFileSyntax.end())
    return known->second;

  auto bufferContents = sourceMgr.getEntireTextForBuffer(bufferID);
  auto sourceFile = swift_ASTGen_parseSourceFile(
      bufferContents, StringRef{"module"}, displayName,
      /*declContextPtr=*/nullptr, BridgedGeneratedSourceFileKindNone);

  sourceFileSyntax[{&sourceMgr, bufferID}] = sourceFile;
  return sourceFile;
}

/// Name the \c #sourceLocation regions of \p sourceFile, the syntax of
/// \p bufferID, as \p sourceMgr does. The parser may have opened a region
/// under a different name than its directive spells (see
/// \c SourceFile::resolveVirtualFileName), and diagnostics should agree with
/// the rest of the compiler about which file a location is in.
static void renameVirtualFilesAsSourceManager(SourceManager &sourceMgr,
                                              unsigned bufferID,
                                              void *sourceFile) {
  BridgedVirtualFile *virtualFiles = nullptr;
  size_t numVirtualFiles = swift_ASTGen_virtualFiles(sourceFile, &virtualFiles);
  llvm::scope_exit freeVirtualFiles([&] {
    swift_ASTGen_freeBridgedVirtualFiles(virtualFiles, numVirtualFiles);
  });

  SourceLoc bufferStart = sourceMgr.getLocForBufferStart(bufferID);
  SmallVector<BridgedStringRef, 1> names;
  bool renamed = false;
  for (size_t i = 0; i != numVirtualFiles; ++i) {
    StringRef name = virtualFiles[i].Name.unbridged();
    if (auto *virtualFile = sourceMgr.getVirtualFile(
            bufferStart.getAdvancedLoc(virtualFiles[i].StartPosition))) {
      renamed |= virtualFile->Name != name;
      name = virtualFile->Name;
    }
    names.push_back(name);
  }

  if (renamed)
    swift_ASTGen_renameVirtualFiles(sourceFile, names.data(), names.size());
}

void DiagnosticBridge::queueBuffer(SourceManager &sourceMgr,
                                   unsigned bufferID) {
  QueuedBuffer knownSourceFile = queuedBuffers[bufferID];
  if (knownSourceFile)
    return;

  // Find the parent and position in parent, if there is one.
  int parentID = -1;
  int positionInParent = 0;
  std::string displayName;
  auto generatedSourceInfo = sourceMgr.getGeneratedSourceInfo(bufferID);
  if (generatedSourceInfo) {
    SourceLoc parentLoc = generatedSourceInfo->originalSourceRange.getEnd();
    if (parentLoc.isValid()) {
      parentID = sourceMgr.findBufferContainingLoc(parentLoc);
      positionInParent = sourceMgr.getLocOffsetInBuffer(parentLoc, parentID);

      // Queue the parent buffer.
      queueBuffer(sourceMgr, parentID);
    }

    if (!generatedSourceInfo->macroName.empty()) {
      if (generatedSourceInfo->attachedMacroCustomAttr)
        displayName = "macro expansion @" + generatedSourceInfo->macroName;
      else
        displayName = "macro expansion #" + generatedSourceInfo->macroName;
    }
  }

  if (displayName.empty()) {
    displayName =
        sourceMgr.getDisplayNameForLoc(sourceMgr.getLocForBufferStart(bufferID))
            .str();
  }

  auto sourceFile = getSourceFileSyntax(sourceMgr, bufferID, displayName);
  // The source manager may only learn of a region once the parser reaches it,
  // which can be after this buffer's syntax was cached, so check every time.
  renameVirtualFilesAsSourceManager(sourceMgr, bufferID, sourceFile);
  swift_ASTGen_addQueuedSourceFile(queuedDiagnostics, bufferID, sourceFile,
                                   (const uint8_t *)displayName.data(),
                                   displayName.size(), parentID,
                                   positionInParent);
  queuedBuffers[bufferID] = sourceFile;
}

SmallVector<unsigned, 1>
DiagnosticBridge::getSourceBufferStack(SourceManager &sourceMgr,
                                       SourceLoc loc) {
  SmallVector<unsigned, 1> stack;
  while (true) {
    if (loc.isInvalid())
      return stack;

    unsigned bufferID = sourceMgr.findBufferContainingLoc(loc);
    stack.push_back(bufferID);

    auto generatedSourceInfo = sourceMgr.getGeneratedSourceInfo(bufferID);
    if (!generatedSourceInfo)
      return stack;

    loc = generatedSourceInfo->originalSourceRange.getStart();
  }
}

DiagnosticBridge::~DiagnosticBridge() {
  if (perFrontendState) {
    swift_ASTGen_destroyPerFrontendDiagnosticState(perFrontendState);
  }

  assert(!queuedDiagnostics && "unflushed diagnostics");
  for (const auto &sourceFileSyntax : sourceFileSyntax) {
    swift_ASTGen_destroySourceFile(sourceFileSyntax.second);
  }
}

#endif // SWIFT_BUILD_SWIFT_SYNTAX
