//===--- ClangIncludePaths.h ------------------------------------*- C++ -*-===//
//
// This source file is part of the Swift.org open source project
//
// Copyright (c) 2014 - 2022 Apple Inc. and the Swift project authors
// Licensed under Apache License v2.0 with Runtime Library Exception
//
// See https://swift.org/LICENSE.txt for license information
// See https://swift.org/CONTRIBUTORS.txt for the list of Swift project authors
//
//===----------------------------------------------------------------------===//

#ifndef SWIFT_CLANG_INCLUDE_PATHS_H
#define SWIFT_CLANG_INCLUDE_PATHS_H

#include "swift/AST/ASTContext.h"

namespace swift {

std::optional<SmallString<128>>
getCxxShimModuleMapPath(SearchPathOptions &opts, const LangOptions &langOpts,
                        const llvm::Triple &triple, llvm::vfs::FileSystem &vfs);

/// Returns the absolute path of the parent module map in the runtime
/// resource directory (`<resource-dir>/module.modulemap`), which declares
/// SwiftShims, SwiftPlatform, and the other modules the standard library
/// depends on, or `std::nullopt` if it doesn't exist.
std::optional<SmallString<128>>
getResourceDirModuleMapPath(const SearchPathOptions &opts,
                            llvm::vfs::FileSystem &vfs);

/// Returns true if \p clangArgs (the `-Xcc` arguments) disable Clang's
/// implicit module map lookup, i.e. the last of `-fimplicit-module-maps` and
/// `-fno-implicit-module-maps` is the latter.
bool implicitModuleMapsDisabled(ArrayRef<std::string> clangArgs);

} // namespace swift

#endif // SWIFT_CLANG_INCLUDE_PATHS_H
