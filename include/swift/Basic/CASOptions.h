//===--- CASOptions.h - CAS & caching options -------------------*- C++ -*-===//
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
//
//  This file defines the CASOptions class, which provides various
//  CAS and caching flags.
//
//===----------------------------------------------------------------------===//

#ifndef SWIFT_BASIC_CASOPTIONS_H
#define SWIFT_BASIC_CASOPTIONS_H

#include "clang/CAS/CASOptions.h"
#include "llvm/ADT/Hashing.h"
#include "llvm/CAS/CASConfiguration.h"
#include "llvm/Support/PrefixMapper.h"

namespace swift {

class CASOptions final {
public:
  /// Enable compiler caching.
  bool EnableCaching = false;

  /// Enable compiler caching remarks.
  bool EnableCachingRemarks = false;

  /// Skip replaying outputs from cache.
  bool CacheSkipReplay = false;

  /// When using EnableCaching, write the output file's hash (as determined by
  /// the CAS hashing schema) as a file extended attribute (xattr).
  bool WriteOutputHashXAttr = false;

  /// Import modules from CAS.
  bool ImportModuleFromCAS = false;

  /// CAS Configuration.
  llvm::cas::CASConfiguration Config;

  /// Clang Include Trees.
  std::string ClangIncludeTree;

  /// Clang Include Tree FileList.
  std::string ClangIncludeTreeFileList;

  /// CacheKey for input file.
  std::string InputFileKey;

  /// Cache key for imported bridging header.
  std::string BridgingHeaderPCHCacheKey;

  /// CAS FS root to be used for dep-scanning.
  std::string DepscanCASFileSystemRootID;

  /// Paths for using the underlying file system instead of CASFS.
  std::vector<std::string> CASFSEscapePaths;

  /// Has immutable file system input.
  bool HasImmutableFileSystem = false;

  /// Read the input files from disk and overlay them on top of the CAS file
  /// system, instead of expecting the CAS to provide them. This makes the
  /// input files editable, and is incompatible with caching since their
  /// content no longer contributes to the cache key.
  bool CASFSInputOverlay = false;

  /// Mapper built from `FrontendOptions::CacheReplayPrefixMap`, applied to
  /// paths in outputs and diagnostics replayed from cache. It maps the
  /// prefixes that the dependency scanner substituted into this invocation
  /// back to the original paths on disk.
  llvm::PrefixMapper CacheReplayPrefixMapper;

  /// Get the CAS configuration flags.
  void enumerateCASConfigurationFlags(
      llvm::function_ref<void(llvm::StringRef)> Callback) const;

  /// Check to see if a CASFileSystem is required.
  bool requireCASFS() const {
    return (EnableCaching || CASFSInputOverlay) &&
           (!ClangIncludeTree.empty() || !ClangIncludeTreeFileList.empty() ||
            !InputFileKey.empty() || !BridgingHeaderPCHCacheKey.empty());
  }

  /// Return a hash code of any components from these options that should
  /// contribute to a Swift Bridging PCH hash.
  llvm::hash_code getPCHHashComponents() const {
    // The CASIDs are generated from scanner, thus not part of the hash since
    // they will always be empty when requested.
    // TODO: Add frozen clang::CASOptions to the hash.
    return llvm::hash_combine(EnableCaching);
  }

  /// Return a hash code of any components from these options that should
  /// contribute to a Swift Dependency Scanning hash.
  llvm::hash_code getModuleScanningHashComponents() const {
    return getPCHHashComponents();
  }
};

} // namespace swift

#endif // SWIFT_BASIC_CASOPTIONS_H
