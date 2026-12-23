//===-------- AbstractSourceFileDepGraphFactory.cpp -----------------------===//
//
// This source file is part of the Swift.org open source project
//
// Copyright (c) 2014 - 2018 Apple Inc. and the Swift project authors
// Licensed under Apache License v2.0 with Runtime Library Exception
//
// See https://swift.org/LICENSE.txt for license information
// See https://swift.org/CONTRIBUTORS.txt for the list of Swift project authors
//
//===----------------------------------------------------------------------===//

#include "swift/AST/AbstractSourceFileDepGraphFactory.h"

// may not all be needed
#include "swift/AST/ASTContext.h"
#include "swift/AST/DiagnosticEngine.h"
#include "swift/AST/FineGrainedDependencies.h"
#include "swift/AST/ParseRequests.h"
#include "swift/Basic/LLVM.h"
#include "swift/Basic/StableHasher.h"
#include "llvm/Support/VirtualOutputBackend.h"

using namespace swift;
using namespace fine_grained_dependencies;

//==============================================================================
// MARK: AbstractSourceFileDepGraphFactory - client interface
//==============================================================================

AbstractSourceFileDepGraphFactory::AbstractSourceFileDepGraphFactory(
    bool hadCompilationError, StringRef swiftDeps, Fingerprint fileFingerprint,
    bool emitDotFileAfterConstruction, DiagnosticEngine &diags,
    llvm::vfs::OutputBackend &backend, bool fingerprintOnlyInvalidation)
    : hadCompilationError(hadCompilationError), swiftDeps(swiftDeps.str()),
      fileFingerprint(fileFingerprint),
      emitDotFileAfterConstruction(emitDotFileAfterConstruction), diags(diags),
      backend(backend),
      fingerprintOnlyInvalidation(fingerprintOnlyInvalidation) {}

SourceFileDepGraph AbstractSourceFileDepGraphFactory::construct() {
  addSourceFileNodesToGraph();
  if (!hadCompilationError) {
    addAllDefinedDecls();
    if (fingerprintOnlyInvalidation)
      addArcsToIncompletelyFingerprintedDecls();
    addAllUsedDecls();
  }
  assert(g.verify());
  if (emitDotFileAfterConstruction)
    g.emitDotFile(backend, swiftDeps, diags);
  return std::move(g);
}

//==============================================================================
// MARK: AbstractSourceFileDepGraphFactory - adding a defined or used Decl
//==============================================================================
void AbstractSourceFileDepGraphFactory::addSourceFileNodesToGraph() {
  g.findExistingNodePairOrCreateAndAddIfNew(
      DependencyKey::createKeyForWholeSourceFile(DeclAspect::interface,
                                                 swiftDeps),
      Fingerprint{fileFingerprint});
}

void AbstractSourceFileDepGraphFactory::addADefinedDecl(
    const DependencyKey &interfaceKey, std::optional<Fingerprint> fingerprint,
    bool hasCompleteFingerprint) {

  auto nodePair =
      g.findExistingNodePairOrCreateAndAddIfNew(interfaceKey, fingerprint);
  if (fingerprintOnlyInvalidation) {
    if (!hasCompleteFingerprint)
      incompletelyFingerprinted.insert(nodePair.getInterface());
    return;
  }
  // A type's fingerprint covers the tokens of its header and body, but not
  // the declarations that those tokens refer to, such as a typealias in
  // another file. When the interface hash changes, it is possible that the
  // type in the file has changed.
  g.addArc(g.getSourceFileNodePair().getInterface(), nodePair.getInterface());
}

std::optional<Fingerprint>
AbstractSourceFileDepGraphFactory::getFingerprintIncludingHeader(
    const IterableDeclContext *idc) {
  auto bodyFingerprint = idc->getBodyFingerprint();
  if (!bodyFingerprint)
    return std::nullopt;

  // A declaration that wasn't parsed with token hashing has no header
  // fingerprint: one from another module, or one parsed by ASTGen. Its body
  // fingerprint is all that's known about it.
  auto headerFingerprint = idc->getHeaderFingerprint();
  if (!headerFingerprint)
    return bodyFingerprint;

  StableHasher hasher = StableHasher::defaultHasher();
  hasher.combine(*headerFingerprint);
  hasher.combine(*bodyFingerprint);
  return Fingerprint{std::move(hasher)};
}

std::optional<Fingerprint>
AbstractSourceFileDepGraphFactory::getFingerprintOfValue(const ValueDecl *value) {
  // Only the parser records a header hash. An accessor's header belongs to its
  // property or subscript.
  const auto *function = dyn_cast<FuncDecl>(value);
  if (!function || isa<AccessorDecl>(function) ||
      !function->getParentSourceFile())
    return std::nullopt;
  auto *mutableFunction = const_cast<FuncDecl *>(function);
  return evaluateOrDefault(function->getASTContext().evaluator,
                           DeclHeaderFingerprintRequest{mutableFunction},
                           std::nullopt);
}

void AbstractSourceFileDepGraphFactory::addExtensionFingerprints(
    ArrayRef<const ExtensionDecl *> extensions) {
  for (const auto *ext : extensions) {
    // Only its own file sees the members of a private or fileprivate
    // extension, and such an extension can't add a conformance, so it doesn't
    // change what users of the extended type see.
    if (ext->getDefaultAccessLevel() <= AccessLevel::FilePrivate)
      continue;
    const auto *nominal = ext->getExtendedNominal();
    if (!nominal)
      continue;
    extensionFingerprints[nominal].push_back(getFingerprintOfContext(ext));
    if (!ext->getHeaderFingerprint())
      typesWithIncompleteExtensions.insert(nominal);
  }
}

void AbstractSourceFileDepGraphFactory::addArcsToIncompletelyFingerprintedDecls() {
  auto *sourceFileInterface = g.getSourceFileNodePair().getInterface();
  g.forEachNode([&](SourceFileDepGraphNode *n) {
    if (n == sourceFileInterface || !n->getIsProvides() ||
        !n->getKey().isInterface())
      return;
    if (!n->getFingerprint() || incompletelyFingerprinted.count(n))
      g.addArc(sourceFileInterface, n);
  });
}

bool AbstractSourceFileDepGraphFactory::hasCompleteFingerprint(const Decl *d) {
  if (const auto *nominal = dyn_cast<NominalTypeDecl>(d))
    if (typesWithIncompleteExtensions.count(nominal))
      return false;
  // Another module covers its own declarations: a change to one changes that
  // module, which every client already depends on.
  if (!d->getDeclContext()->getParentSourceFile())
    return true;
  if (const auto *idc = dyn_cast<IterableDeclContext>(d))
    return idc->getHeaderFingerprint().has_value();
  if (const auto *value = dyn_cast<ValueDecl>(d))
    return AbstractSourceFileDepGraphFactory::getFingerprintOfValue(value)
        .has_value();
  return false;
}

std::optional<Fingerprint>
AbstractSourceFileDepGraphFactory::getFingerprintIfAny(NodeKind kind,
                                                       const Decl *d) {
  const auto *idc = dyn_cast<IterableDeclContext>(d);
  if (!idc) {
    const auto *value = dyn_cast<ValueDecl>(d);
    if (value && kind == NodeKind::topLevel)
      return getFingerprintOfValue(value);
    return std::nullopt;
  }
  auto fingerprint = getFingerprintOfContext(idc);
  if (!fingerprint ||
      (kind != NodeKind::nominal && kind != NodeKind::potentialMember))
    return fingerprint;

  // An extension's own node keeps the extension's fingerprint.
  const auto *nominal = dyn_cast<NominalTypeDecl>(d);
  if (!nominal)
    return fingerprint;
  auto found = extensionFingerprints.find(nominal);
  if (found == extensionFingerprints.end())
    return fingerprint;

  // If an extension has no fingerprint, keep the type's own fingerprint, as
  // before. Sort the others, so that the result doesn't depend on the order of
  // the files or the declarations.
  SmallVector<Fingerprint, 2> extensions;
  for (const auto &extensionFingerprint : found->second) {
    if (!extensionFingerprint)
      return fingerprint;
    extensions.push_back(*extensionFingerprint);
  }
  llvm::sort(extensions);

  StableHasher hasher = StableHasher::defaultHasher();
  hasher.combine(*fingerprint);
  for (const auto &extension : extensions)
    hasher.combine(extension);
  return Fingerprint{std::move(hasher)};
}

void AbstractSourceFileDepGraphFactory::addAUsedDecl(
    const DependencyKey &defKey, const DependencyKey &useKey) {
  auto *defNode = g.findExistingNodeOrCreateIfNew(defKey, std::nullopt,
                                                  false /* = !isProvides */);

  // If the depended-upon node is defined in this file, then don't
  // create an arc to the user, when the user is the whole file.
  // Otherwise, if the defNode's type-body fingerprint changes,
  // the whole file will be marked as dirty, losing the benefit of the
  // fingerprint.

  //  if (defNode->getIsProvides() &&
  //      useKey.getKind() == NodeKind::sourceFileProvide)
  //    return;

  // Turns out the above three lines cause miscompiles, so comment them out
  // for now. We might want them back if we can change the inputs to this
  // function to be more precise.

  // Example of a miscompile:
  // In main.swift
  // func foo(_: Any) { print("Hello Any") }
  //    foo(123)
  // Then add the following line to another file:
  // func foo(_: Int) { print("Hello Int") }
  // Although main.swift needs to get recompiled, the commented-out code below
  // prevents that.

  auto nullableUse = g.findExistingNode(useKey);
  assert(nullableUse.isNonNull() && "Use must be an already-added provides");
  auto *useNode = nullableUse.get();
  assert(useNode->getIsProvides() && "Use (using node) must be a provides");
  g.addArc(defNode, useNode);
}

void AbstractSourceFileDepGraphFactory::addAnExternalDependency(
    const DependencyKey &defKey, const DependencyKey &useKey,
    std::optional<Fingerprint> maybeFP) {
  auto *defNode = g.findExistingNodeOrCreateIfNew(defKey, maybeFP,
                                                  false /* = !isProvides */);

  auto nullableUse = g.findExistingNode(useKey);
  assert(nullableUse.isNonNull() && "Use must be an already-added provides");
  auto *useNode = nullableUse.get();
  assert(useNode->getIsProvides() && "Use (using node) must be a provides");
  g.addArc(defNode, useNode);
}
