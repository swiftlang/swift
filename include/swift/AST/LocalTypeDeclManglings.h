//===--- LocalTypeDeclManglings.h - Local type lookup manglings -*- C++ -*-===//
//
// This source file is part of the Swift.org open source project
//
// Copyright (c) 2026 Apple Inc. and the Swift project authors
// Licensed under Apache License v2.0 with Runtime Library Exception
//
// See https://swift.org/LICENSE.txt for license information
// See https://swift.org/CONTRIBUTORS.txt for the list of Swift project authors
//
//===----------------------------------------------------------------------===//

#ifndef SWIFT_AST_LOCALTYPEDECLMANGLINGS_H
#define SWIFT_AST_LOCALTYPEDECLMANGLINGS_H

#include "swift/Basic/LLVM.h"
#include "llvm/ADT/ArrayRef.h"
#include "llvm/ADT/STLExtras.h"
#include "llvm/ADT/SmallVector.h"
#include "llvm/ADT/StringRef.h"
#include <string>

namespace swift {
namespace Mangle {

/// The manglings that can be used to look up a local type declaration by the
/// mangled name of its type. Runtime metadata respects `@_originallyDefinedIn`
/// and the ABI name of `_Concurrency`, but USRs don't, so the manglings can
/// differ.
class LocalTypeDeclManglings {
  /// The distinct manglings.
  SmallVector<std::string, 2> Manglings;

public:
  LocalTypeDeclManglings() = default;

  /// Adds \p mangling, unless it's already present.
  void add(std::string &&mangling) {
    if (!llvm::is_contained(Manglings, mangling))
      Manglings.push_back(std::move(mangling));
  }

  /// The distinct manglings that can refer to the local type.
  ArrayRef<std::string> getManglings() const { return Manglings; }

  /// Whether \p mangledName is one of the manglings.
  bool matches(StringRef mangledName) const {
    return llvm::is_contained(Manglings, mangledName);
  }
};

} // end namespace Mangle
} // end namespace swift

#endif
