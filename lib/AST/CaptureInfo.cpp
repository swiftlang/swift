//===--- CaptureInfo.cpp - Data Structure for Capture Lists ---------------===//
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

#include "swift/AST/CaptureInfo.h"
#include "swift/AST/ASTContext.h"
#include "swift/AST/Decl.h"
#include "swift/AST/Expr.h"
#include "swift/AST/GenericEnvironment.h"
#include "llvm/Support/raw_ostream.h"

using namespace swift;

CapturedValue::CapturedValue(Expr *Val, unsigned Flags)
    : Value(Val), Flags(Flags), Loc(SourceLoc()) {
  assert(isa<OpaqueValueExpr>(Val) || isa<PackElementExpr>(Val));
}

bool CapturedValue::isPackElement() const {
  return isExpr() && isa<PackElementExpr>(getExpr());
}
bool CapturedValue::isOpaqueValue() const {
  return isExpr() && isa<OpaqueValueExpr>(getExpr());
}

OpaqueValueExpr *CapturedValue::getOpaqueValue() const {
  return dyn_cast_or_null<OpaqueValueExpr>(getExpr());
}

PackElementExpr *CapturedValue::getPackElement() const {
  return dyn_cast_or_null<PackElementExpr>(getExpr());
}

Type CapturedValue::getPackElementType() const {
  return getPackElement()->getType();
}

ArrayRef<CapturedValue>
CaptureInfo::CaptureInfoStorage::getCaptures() const {
  return llvm::ArrayRef(this->getTrailingObjects<CapturedValue>(), NumCapturedValues);
}

ArrayRef<GenericEnvironment *>
CaptureInfo::CaptureInfoStorage::getGenericEnvironments() const {
  return llvm::ArrayRef(this->getTrailingObjects<GenericEnvironment *>(), NumGenericEnvironments);
}

ArrayRef<CapturedType>
CaptureInfo::CaptureInfoStorage::getCapturedTypes() const {
  return llvm::ArrayRef(this->getTrailingObjects<CapturedType>(), NumCapturedTypes);
}

//===----------------------------------------------------------------------===//
//                             MARK: CaptureInfo
//===----------------------------------------------------------------------===//

CaptureInfo::CaptureInfo(ASTContext &ctx, ArrayRef<CapturedValue> captures,
                         DynamicSelfType *dynamicSelf,
                         OpaqueValueExpr *opaqueValue,
                         OptionSet<Flags> flags,
                         ArrayRef<GenericEnvironment *> genericEnv,
                         ArrayRef<CapturedType> capturedTypes) {
  static_assert(IsTriviallyDestructible<CapturedValue>::value,
                "Capture info is alloc'd on the ASTContext and not destroyed");
  static_assert(IsTriviallyDestructible<CaptureInfo::CaptureInfoStorage>::value,
                "Capture info is alloc'd on the ASTContext and not destroyed");

  // These are the only kinds of local generic environment we can capture right now.
#ifndef NDEBUG
  for (auto *env : genericEnv) {
    assert(env->getKind() == GenericEnvironment::Kind::Element || env->getKind() == GenericEnvironment::Kind::Existential);
  }
#endif

  if (captures.empty() && genericEnv.empty() && !dynamicSelf && !opaqueValue &&
      capturedTypes.empty()) {
    *this = CaptureInfo::empty();
    StorageAndFlags.setInt(flags);
    return;
  }

  size_t storageToAlloc =
      CaptureInfoStorage::totalSizeToAlloc<CapturedValue,
                                           GenericEnvironment *,
                                           CapturedType>(captures.size(),
                                                         genericEnv.size(),
                                                         capturedTypes.size());
  void *storageBuf = ctx.Allocate(storageToAlloc, alignof(CaptureInfoStorage));
  auto *storage = new (storageBuf) CaptureInfoStorage(dynamicSelf,
                                                      opaqueValue,
                                                      captures.size(),
                                                      genericEnv.size(),
                                                      capturedTypes.size());
  StorageAndFlags.setPointerAndInt(storage, flags);
  std::uninitialized_copy(captures.begin(), captures.end(),
                          storage->getTrailingObjects<CapturedValue>());
  std::uninitialized_copy(genericEnv.begin(), genericEnv.end(),
                          storage->getTrailingObjects<GenericEnvironment *>());
  std::uninitialized_copy(capturedTypes.begin(), capturedTypes.end(),
                          storage->getTrailingObjects<CapturedType>());
}

CaptureInfo CaptureInfo::empty() {
  static const CaptureInfoStorage empty{/*dynamicSelf*/nullptr,
                                        /*opaqueValue*/nullptr,
                                        0, 0, 0};
  CaptureInfo result;
  result.StorageAndFlags.setPointer(&empty);
  return result;
}

bool CaptureInfo::isTrivial() const {
  assert(hasBeenComputed());
  return getCaptures().empty() && !hasGenericParamCaptures() &&
         !hasDynamicSelfCapture() && !hasOpaqueValueCapture() &&
         !needsImplicitIsolationCapture();
}

VarDecl *CaptureInfo::getIsolatedParamCapture() const {
  for (const auto &capture : getCaptures()) {
    // NOTE: isLocalCapture() returns false if we have dynamic self metadata
    // since dynamic self metadata is never an isolated capture. So we can just
    // call isLocalCapture without checking for dynamic self metadata.
    if (!capture.isLocalCapture())
      continue;

    // If we captured an isolated parameter, return it.
    if (auto param = dyn_cast_or_null<ParamDecl>(capture.getDecl())) {
      // If we have captured an isolated parameter, return it.
      if (param->isIsolated())
        return param;
    }

    // If we captured 'self', check whether it is (still) isolated.
    if (auto var = dyn_cast_or_null<VarDecl>(capture.getDecl())) {
      if (var->isSelfParamCapture() && var->isSelfParamCaptureIsolated())
        return var;
    }
  }

  return nullptr;
}

LLVM_ATTRIBUTE_USED void CaptureInfo::dump() const {
  print(llvm::errs());
  llvm::errs() << '\n';
}

void CaptureInfo::print(raw_ostream &OS) const {
  OS << "captures=(";

  bool printedFlag = false;
  auto printFlag = [&](StringRef flag) {
    if (printedFlag)
      OS << ' ';
    OS << flag;
    printedFlag = true;
  };
  if (hasGenericParamCaptures())
    printFlag("<generic>");
  if (hasDynamicSelfCapture())
    printFlag("<dynamic_self>");
  if (hasOpaqueValueCapture())
    printFlag("<opaque_value>");
  if (needsImplicitIsolationCapture())
    printFlag("<isolation>");
  if (printedFlag && !getCaptures().empty())
    OS << ' ';

  interleave(getCaptures(),
             [&](const CapturedValue &capture) {
               if (capture.getDecl())
                 OS << capture.getDecl()->getBaseName();
               else if (capture.isPackElement()) {
                 OS << "[pack element] ";
                 capture.getPackElement()->dump(OS);
               } else if (capture.isOpaqueValue()) {
                 OS << "[opaque] ";
                 capture.getOpaqueValue()->dump(OS);
               } else {
                 OS << "[unknown] ";
                 assert(false);
               }

               if (capture.isDirect())
                 OS << "<direct>";
               if (capture.isNoEscape())
                 OS << "<noescape>";
               if (capture.isConsumed())
                 OS << "<consumed>";
               if (capture.isSending())
                 OS << "<sending>";
             },
             [&] { OS << ", "; });

  interleave(getGenericEnvironments(),
             [&](GenericEnvironment *genericEnv) {
               switch (genericEnv->getKind()) {
                 case GenericEnvironment::Kind::Primary:
                   OS << " primary_archetype";
                   break;
                 case GenericEnvironment::Kind::Opaque:
                   OS << " opaque_archetype";
                   break;
                 case GenericEnvironment::Kind::Existential:
                   OS << " existential_archetype";
                   break;
                 case GenericEnvironment::Kind::Element:
                   OS << " shape_class=";
                   OS << genericEnv->getOpenedElementShapeClass();
                   break;
               }
             },
             [&] { OS << ","; });

  interleave(getCapturedTypes(),
             [&](CapturedType type) {
               OS << " type=" << type.getType().getString();
             },
             [&] { OS << ","; });
  OS << ')';
}

//===----------------------------------------------------------------------===//
//                            MARK: CapturedValue
//===----------------------------------------------------------------------===//

bool CapturedValue::isLocalCapture() const {
  auto *decl = dyn_cast_if_present<ValueDecl *>(Value);
  return decl && decl->isLocalCapture();
}
