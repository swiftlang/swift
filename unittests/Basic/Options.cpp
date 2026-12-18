//===--- Options.cpp ------------------------------------------------------===//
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

#include "swift/Option/Options.h"
#include "llvm/Option/Option.h"
#include "gtest/gtest.h"

using namespace swift;
using namespace swift::options;

TEST(Options, outputPathCacheInvariant) {
  auto optTable = createSwiftOptTable();
  // 0 is OP_INVALD
  for (auto id = 1; id < LastOption; ++id) {
    auto opt = optTable->getOption(id);
    // Only check the flag accepted by swift-frontend.
    if (!opt.hasFlag(SwiftFlags::FrontendOption))
      continue;

    // The following two options are only accepted by migrator.
    if (id == OPT_emit_migrated_file_path || id == OPT_emit_remap_file_path)
      continue;

    auto name = opt.getName();
    // Check that if a flag matches the convention `-emit-*-path{=}`, it should
    // be a path to an output file and should be marked as cache invariant.
    if (name.starts_with("emit") &&
        (name.ends_with("-path") || name.ends_with("-path=")))
      ASSERT_TRUE(opt.hasFlag(SwiftFlags::CacheInvariant));
  }
}

/// Whether \p opt is labelled as taking a file system path.
static bool isLabelledAsPath(const llvm::opt::Option &opt) {
  return opt.hasFlag(SwiftFlags::ArgumentIsPath) ||
         opt.hasFlag(SwiftFlags::ArgumentIsEqualKeyedPath);
}

/// Options that show their argument as "<path>", but must not be labelled as
/// taking a path, because the argument must not be resolved or remapped.
static bool isPathMetaVarExempt(unsigned id) {
  switch (id) {
  // It is what other paths are resolved against.
  case OPT_working_directory:
  // It is written into the debug info as is, so that it can stay relative.
  case OPT_file_compilation_dir:
  // It is only printed into the generated header as an include path.
  case OPT_bridging_header_directory_for_print:
  // It is a CAS ID when compilation caching is enabled.
  case OPT_explicit_swift_module_map:
  // It is only used to find the driver, not as an input of the compilation.
  case OPT_new_driver_path:
    return true;
  default:
    return false;
  }
}

TEST(Options, pathMetaVarIsLabelledAsPath) {
  // Tools act on the ArgumentIsPath flag, not on the MetaVarName. The driver
  // resolves such an argument against -working-directory, and when compilation
  // caching uses prefix mapping, the driver and the dependency scanner remap
  // it, so that the frontend finds the file in the CAS file system. An option
  // that shows its argument as "<path>" without the flag skips all of that.
  //
  // If this fails for your option:
  // - If the argument is a file system path, add ArgumentIsPath, or
  //   ArgumentIsEqualKeyedPath if the argument is <key>=<path>.
  // - If the argument is not a file system path, such as an install name or a
  //   prefix to map paths to, use a MetaVarName that says what it is instead.
  // - Only add the option to isPathMetaVarExempt if it takes a path that must
  //   not be resolved against -working-directory or remapped.
  auto optTable = createSwiftOptTable();
  // 0 is OPT_INVALID
  for (unsigned id = 1; id < LastOption; ++id) {
    auto opt = optTable->getOption(id);
    if (opt.getMetaVar() != "<path>" || isPathMetaVarExempt(id))
      continue;
    EXPECT_TRUE(isLabelledAsPath(opt))
        << "-" << opt.getName().str()
        << " has MetaVarName<\"<path>\"> but not ArgumentIsPath";
  }
}

/// Frontend-only options that take a path that affects the compilation output,
/// which are fine because their path does not need to be remapped by the
/// driver.
static bool isFrontendOnlyPathExempt(unsigned id) {
  switch (id) {
  // These are created by the driver or the dependency scanner with the
  // remapped path:
  // - Created by the driver for the primary input files.
  case OPT_primary_file:
  // - Created by the driver from -const-gather-protocols-list.
  case OPT_const_gather_protocols_file:
  // - Created by the driver for the blocklists in the toolchain.
  case OPT_block_list_file:
  // - Created by the dependency scanner for the main module.
  case OPT_resolved_in_process_plugin_server_path:
  // - Created by the dependency scanner for interface builds.
  case OPT_candidate_module_file:
  // The migrator is deprecated and does not support compilation caching.
  case OPT_emit_migrated_file_path:
  case OPT_emit_remap_file_path:
    return true;
  default:
    return false;
  }
}

TEST(Options, frontendOnlyPathOptionIsCacheInvariant) {
  // When compilation caching uses prefix mapping, the frontend reads its inputs
  // from the CAS file system, where they are stored under the remapped paths.
  // The driver remaps the paths of the options that it forwards to the
  // frontend, but it does not know about frontend-only options, which can only
  // be passed with -Xfrontend. The path of such an option is not remapped, the
  // file is not found in the CAS file system, and the cached compilation
  // fails. This is fine only if the path does not affect the outputs, such as
  // the path of an output file, which is not part of the cache key.
  //
  // If this fails for your option:
  // - If the path does not affect the content of the outputs, mark the option
  //   CacheInvariant.
  // - Otherwise, make it a driver option by removing NoDriverOption, and have
  //   swift-driver forward it with the path remapped. If the frontend reads
  //   the file, the dependency scanner also needs to add it to the CAS file
  //   system of the module.
  // - Only add the option to isFrontendOnlyPathExempt if it is not meant to be
  //   passed by users, and the driver or the dependency scanner creates it
  //   with the remapped path.
  auto optTable = createSwiftOptTable();
  // 0 is OPT_INVALID
  for (unsigned id = 1; id < LastOption; ++id) {
    auto opt = optTable->getOption(id);
    if (!opt.hasFlag(SwiftFlags::FrontendOption) ||
        !opt.hasFlag(SwiftFlags::NoDriverOption))
      continue;
    if (!isLabelledAsPath(opt) || isFrontendOnlyPathExempt(id))
      continue;
    EXPECT_TRUE(opt.hasFlag(SwiftFlags::CacheInvariant))
        << "frontend-only option -" << opt.getName().str()
        << " takes a path but is not CacheInvariant";
  }
}
