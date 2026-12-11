//===----- AbstractSourceFileDepGraphFactory.h ----------------------*- C++ -*-===//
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

#ifndef SWIFT_AST_SOURCE_FILE_DEP_GRAPH_CONSTRUCTOR_H
#define SWIFT_AST_SOURCE_FILE_DEP_GRAPH_CONSTRUCTOR_H

#include "swift/AST/Decl.h"
#include "swift/AST/DeclContext.h"
#include "swift/AST/FineGrainedDependencies.h"
#include "llvm/ADT/DenseMap.h"
#include "llvm/ADT/DenseSet.h"
#include "llvm/ADT/SmallVector.h"
#include "llvm/Support/VirtualOutputBackend.h"
#include <optional>

namespace swift {
class DiagnosticEngine;
namespace fine_grained_dependencies {

/// Abstract class for building a \c SourceFileDepGraph from either a real
/// \c SourceFile or a unit test
class AbstractSourceFileDepGraphFactory {
protected:
  /// If there was an error, cannot get accurate info.
  const bool hadCompilationError;

  /// The name of the swiftDeps file.
  const std::string swiftDeps;

  /// The fingerprint of the whole file
  Fingerprint fileFingerprint;

  /// For debugging
  const bool emitDotFileAfterConstruction;

  DiagnosticEngine &diags;

  /// OutputBackend.
  llvm::vfs::OutputBackend &backend;

  /// Add an arc from the source-file node only to a declaration without a
  /// complete fingerprint. See hasCompleteFingerprint.
  const bool fingerprintOnlyInvalidation;

  /// Graph under construction
  SourceFileDepGraph g;

public:
  /// Expose this layer to enable faking up a constructor for testing.
  /// See the instance variable comments for explanation.
  AbstractSourceFileDepGraphFactory(bool hadCompilationError,
                                    StringRef swiftDeps,
                                    Fingerprint fileFingerprint,
                                    bool emitDotFileAfterConstruction,
                                    DiagnosticEngine &diags,
                                    llvm::vfs::OutputBackend &outputBackend,
                                    bool fingerprintOnlyInvalidation = false);

  virtual ~AbstractSourceFileDepGraphFactory() = default;

  /// Create a SourceFileDepGraph.
  SourceFileDepGraph construct();

private:
  void addSourceFileNodesToGraph();

  /// With fingerprint-only invalidation, add the arc from the source-file node
  /// to each defined declaration without a complete fingerprint. This runs
  /// after all declarations are added, because a later declaration with the
  /// same key can erase a node's fingerprint.
  void addArcsToIncompletelyFingerprintedDecls();

  /// Add the "provides" nodes when mocking up a graph
  virtual void addAllDefinedDecls() = 0;

  /// Add the "depends" nodes and arcs when mocking a graph
  virtual void addAllUsedDecls() = 0;

protected:
  /// Given an array of Decls or pairs of them in \p declsOrPairs
  /// create node pairs for context and name
  template <NodeKind kind, typename ContentsT>
  void addAllDefinedDeclsOfAGivenType(std::vector<ContentsT> &contentsVec) {
    for (const auto &declOrPair : contentsVec) {
      auto fp = getFingerprintIfAny(kind, declOrPair);
      auto key = DependencyKey::Builder{kind, DeclAspect::interface}
                    .withContext(declOrPair)
                    .withName(declOrPair)
                    .build();
      addADefinedDecl(key, fp, hasCompleteFingerprint(declOrPair));
    }
  }

  /// Add an pair of interface, implementation nodes to the graph, which
  /// represent some \c Decl defined in this source file. \param key the
  /// interface key of the pair
  void addADefinedDecl(const DependencyKey &key,
                       std::optional<Fingerprint> fingerprint,
                       bool hasCompleteFingerprint);

  /// Whether the fingerprint of \p d covers the whole declaration: \p d comes
  /// from another module, which covers it, or the parser recorded a header
  /// hash for it. A type also needs a header hash for each of its extensions
  /// in this graph.
  bool hasCompleteFingerprint(const Decl *d);
  bool hasCompleteFingerprint(
      std::pair<const NominalTypeDecl *, const ValueDecl *>) {
    return false;
  }

  void addAUsedDecl(const DependencyKey &def, const DependencyKey &use);

  /// Add an external dependency node to the graph. If the provided fingerprint
  /// is not \c None, it is added to the def key.
  void
  addAnExternalDependency(const DependencyKey &def, const DependencyKey &use,
                          std::optional<Fingerprint> dependencyFingerprint);

  /// Record the fingerprints of \p extensions, so that the nodes of each
  /// extended type in this graph also cover the type's extensions. Call it
  /// before adding the nodes.
  void addExtensionFingerprints(ArrayRef<const ExtensionDecl *> extensions);

  std::optional<Fingerprint>
  getFingerprintIfAny(NodeKind,
                      std::pair<const NominalTypeDecl *, const ValueDecl *>) {
    return std::nullopt;
  }

  /// The fingerprint of the node of kind \p kind for \p d. The \c nominal
  /// and \c potentialMember nodes of a type also cover the type's extensions
  /// in this graph, because an extension can add a conformance or a nested
  /// type that clients see through those nodes.
  std::optional<Fingerprint> getFingerprintIfAny(NodeKind kind, const Decl *d);

  /// The body fingerprint of \p idc, combined with its header fingerprint (see
  /// IterableDeclContext::getHeaderFingerprint) if it has one.
  static std::optional<Fingerprint>
  getFingerprintIncludingHeader(const IterableDeclContext *idc);

  /// The fingerprint of a type or an extension. A subclass can add to it.
  virtual std::optional<Fingerprint>
  getFingerprintOfContext(const IterableDeclContext *idc) {
    return getFingerprintIncludingHeader(idc);
  }

  /// The fingerprint of the \c topLevel node of a declaration that isn't a
  /// type or an extension. A function's fingerprint covers its header, through
  /// the '{' of its body. Other declarations have none. A subclass can add to
  /// it.
  virtual std::optional<Fingerprint>
  getFingerprintOfValue(const ValueDecl *value);

private:
  /// The fingerprints of the extensions in this graph, by extended type. An
  /// extension without a fingerprint is recorded as \c None.
  llvm::DenseMap<const NominalTypeDecl *,
                 SmallVector<std::optional<Fingerprint>, 2>>
      extensionFingerprints;

  /// The types with an extension in this graph that has no header hash.
  llvm::DenseSet<const NominalTypeDecl *> typesWithIncompleteExtensions;

  /// The defined nodes whose fingerprint doesn't cover the whole declaration.
  llvm::DenseSet<const SourceFileDepGraphNode *> incompletelyFingerprinted;
};

} // namespace fine_grained_dependencies
} // namespace swift

#endif // SWIFT_AST_SOURCE_FILE_DEP_GRAPH_CONSTRUCTOR_H
