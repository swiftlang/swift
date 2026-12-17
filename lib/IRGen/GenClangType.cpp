//===--- GenClangType.cpp - Swift IR Generation For Types -----------------===//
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
// Wrapper functions for creating Clang types from Swift types.
//
//===----------------------------------------------------------------------===//

#include "IRGenModule.h"

#include "swift/AST/ASTContext.h"
#include "swift/AST/Types.h"
#include "swift/ClangImporter/ClangImporter.h"

#include "clang/AST/ASTContext.h"
#include "clang/AST/CanonicalType.h"
#include "clang/AST/Type.h"

using namespace swift;
using namespace irgen;

clang::CanQualType IRGenModule::getClangType(CanType type) {
  auto *ty = type->getASTContext().getClangTypeForIRGen(type);
  return ty ? ty->getCanonicalTypeUnqualified() : clang::CanQualType();
}

clang::CanQualType IRGenModule::getClangType(SILType type) {
  return getClangType(type.getASTType());
}

clang::CanQualType IRGenModule::getClangType(SILParameterInfo params,
                                             CanSILFunctionType funcTy) {
  auto paramTy = params.getSILStorageType(getSILModule(), funcTy,
                                          getMaximalTypeExpansionContext());
  // A `Ref` of a cell is passed like the reference or pointer it spells, as
  // a pointer to `T`.
  bool isConst;
  if (Type referent =
          importer::getCellReferent(paramTy.getASTType(), isConst)) {
    auto pointee = getClangType(referent->getCanonicalType());
    if (isConst)
      pointee = getClangASTContext().getCanonicalType(pointee.withConst());
    return getClangASTContext().getPointerType(pointee);
  }
  auto clangType = getClangType(paramTy);
  // @block_storage types must be @inout_aliasable and have
  // special lowering
  if (!paramTy.is<SILBlockStorageType>()) {
    // A C++ rvalue reference may be moved from, so it is not const.
    if (params.isIndirectMutating() ||
        params.getConvention() == ParameterConvention::Indirect_In_CXX) {
      return getClangASTContext().getPointerType(clangType);
    }
    if (params.isFormalIndirect() &&
        // Sensitive return types are represented as indirect return value in SIL,
        // but are returned as values (if small) in LLVM IR.
        !paramTy.isSensitive()) {
      auto constTy =
        getClangASTContext().getCanonicalType(clangType.withConst());
      return getClangASTContext().getPointerType(constTy);
    }
  }
  return clangType;
}
