//===--- GenHeap.cpp - Layout of heap objects and their metadata ----------===//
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
//  This file implements routines for arbitrary Swift-native heap objects,
//  such as layout and reference-counting.
//
//===----------------------------------------------------------------------===//

#include "llvm/ADT/BitVector.h"
#include "llvm/IR/DerivedTypes.h"
#include "llvm/IR/Function.h"
#include "llvm/IR/GlobalVariable.h"
#include "llvm/IR/Intrinsics.h"
#include "llvm/Support/Compiler.h"
#include "llvm/Support/ErrorHandling.h"
#include "llvm/Support/SipHash.h"

#include "swift/Basic/SourceLoc.h"
#include "swift/ABI/MetadataValues.h"
#include "swift/AST/ASTContext.h"
#include "swift/AST/GenericEnvironment.h"
#include "swift/AST/IRGenOptions.h"
#include "swift/SIL/SILModule.h"

#include "ConstantBuilder.h"
#include "Explosion.h"
#include "GenClass.h"
#include "GenMeta.h"
#include "GenPointerAuth.h"
#include "GenProto.h"
#include "GenType.h"
#include "HeapTypeInfo.h"
#include "IRGenDebugInfo.h"
#include "IRGenFunction.h"
#include "IRGenModule.h"
#include "IndirectTypeInfo.h"
#include "MetadataRequest.h"
#include "TypeLayout.h"

#include "GenHeap.h"

using namespace swift;
using namespace irgen;

namespace {
#define NEVER_LOADABLE_CHECKED_REF_STORAGE_HELPER(Name, Nativeness)            \
  class Nativeness##Name##ReferenceTypeInfo                                    \
      : public IndirectTypeInfo<Nativeness##Name##ReferenceTypeInfo,           \
                                FixedTypeInfo> {                               \
    llvm::PointerIntPair<llvm::Type *, 1, bool> ValueTypeAndIsOptional;        \
                                                                               \
  public:                                                                      \
    TypeLayoutEntry *                                                          \
    buildTypeLayoutEntry(IRGenModule &IGM, SILType T,                          \
                         bool useStructLayouts) const override {               \
      if (!useStructLayouts) {                                                 \
        return IGM.typeLayoutCache.getOrCreateTypeInfoBasedEntry(*this, T);    \
      }                                                                        \
      return IGM.typeLayoutCache.getOrCreateScalarEntry(                       \
          *this, T, ScalarKind::Nativeness##Name##Reference);                  \
    }                                                                          \
    Nativeness##Name##ReferenceTypeInfo(llvm::Type *valueType,                 \
                                        llvm::Type *type, Size size,           \
                                        Alignment alignment,                   \
                                        SpareBitVector &&spareBits,            \
                                        bool isOptional,                       \
                                        bool isNonTransferable)                \
        : IndirectTypeInfo(type, size, std::move(spareBits), alignment,        \
                           IsNotTriviallyDestroyable, IsNotBitwiseTakable,     \
                           IsCopyable, IsFixedSize, IsABIAccessible),          \
          ValueTypeAndIsOptional(valueType, isOptional) {                      \
      /* FIXME: These references only have atomic runtime entry points. */     \
      (void)isNonTransferable;                                                 \
    }                                                                          \
    void initializeWithCopy(IRGenFunction &IGF, Address destAddr,              \
                            Address srcAddr, SILType T,                        \
                            bool isOutlined) const override {                  \
      IGF.emit##Nativeness##Name##CopyInit(destAddr, srcAddr);                 \
    }                                                                          \
    void initializeWithTake(IRGenFunction &IGF, Address destAddr,              \
                            Address srcAddr, SILType T, bool isOutlined,       \
                            bool zeroizeIfSensitive) const override {          \
      IGF.emit##Nativeness##Name##TakeInit(destAddr, srcAddr);                 \
    }                                                                          \
    void assignWithCopy(IRGenFunction &IGF, Address destAddr, Address srcAddr, \
                        SILType T, bool isOutlined) const override {           \
      IGF.emit##Nativeness##Name##CopyAssign(destAddr, srcAddr);               \
    }                                                                          \
    void assignWithTake(IRGenFunction &IGF, Address destAddr, Address srcAddr, \
                        SILType T, bool isOutlined) const override {           \
      IGF.emit##Nativeness##Name##TakeAssign(destAddr, srcAddr);               \
    }                                                                          \
    void destroy(IRGenFunction &IGF, Address addr, SILType T,                  \
                 bool isOutlined) const override {                             \
      IGF.emit##Nativeness##Name##Destroy(addr);                               \
    }                                                                          \
    unsigned getFixedExtraInhabitantCount(IRGenModule &IGM) const override {   \
      auto count = IGM.getReferenceStorageExtraInhabitantCount(                \
          ReferenceOwnership::Name, ReferenceCounting::Nativeness);            \
      return count - ValueTypeAndIsOptional.getInt();                          \
    }                                                                          \
    APInt getFixedExtraInhabitantValue(IRGenModule &IGM, unsigned bits,        \
                                       unsigned index) const override {        \
      return IGM.getReferenceStorageExtraInhabitantValue(                      \
          bits, index + ValueTypeAndIsOptional.getInt(),                       \
          ReferenceOwnership::Name, ReferenceCounting::Nativeness);            \
    }                                                                          \
    llvm::Value *getExtraInhabitantIndex(IRGenFunction &IGF, Address src,      \
                                         SILType T,                            \
                                         bool isOutlined) const override {     \
      return IGF.getReferenceStorageExtraInhabitantIndex(                      \
          src, ReferenceOwnership::Name, ReferenceCounting::Nativeness);       \
    }                                                                          \
    void storeExtraInhabitant(IRGenFunction &IGF, llvm::Value *index,          \
                              Address dest, SILType T,                         \
                              bool isOutlined) const override {                \
      return IGF.storeReferenceStorageExtraInhabitant(                         \
          index, dest, ReferenceOwnership::Name,                               \
          ReferenceCounting::Nativeness);                                      \
    }                                                                          \
    APInt getFixedExtraInhabitantMask(IRGenModule &IGM) const override {       \
      return IGM.getReferenceStorageExtraInhabitantMask(                       \
          ReferenceOwnership::Name, ReferenceCounting::Nativeness);            \
    }                                                                          \
    llvm::Type *getOptionalIntType() const {                                   \
      return llvm::IntegerType::get(                                           \
          ValueTypeAndIsOptional.getPointer()->getContext(),                   \
          getFixedSize().getValueInBits());                                    \
    }                                                                          \
    void printForAbstractTypeLayoutInfo(IRGenModule &IGM,                      \
                                        llvm::raw_ostream &OS,                 \
                                        unsigned indentation) const override { \
      printForAbstractTypeLayoutInfoBase(IGM, OS, indentation, this);          \
    }                                                                          \
    std::unique_ptr<SerializableHiddenTypeInfoRepresentation>                  \
    createSerializableHiddenTypeInfoRepresentation(                            \
        IRGenModule &) const override {                                        \
      unsupportedSerializableHiddenTypeInfoRepresentation();                   \
    }                                                                          \
  };
#define ALWAYS_LOADABLE_CHECKED_REF_STORAGE_HELPER(Name, Nativeness)           \
  class Nativeness##Name##ReferenceTypeInfo                                    \
      : public SingleScalarTypeInfo<Nativeness##Name##ReferenceTypeInfo,       \
                                    LoadableTypeInfo> {                        \
    llvm::PointerIntPair<llvm::Type *, 1, bool> ValueTypeAndIsOptional;        \
    bool IsNonTransferable;                                                    \
                                                                               \
  public:                                                                      \
    Nativeness##Name##ReferenceTypeInfo(llvm::Type *valueType,                 \
                                        llvm::Type *type, Size size,           \
                                        Alignment alignment,                   \
                                        SpareBitVector &&spareBits,            \
                                        bool isOptional,                       \
                                        bool isNonTransferable)                \
        : SingleScalarTypeInfo(type, size, std::move(spareBits), alignment,    \
                               IsNotTriviallyDestroyable, IsCopyable,          \
                               IsFixedSize, IsABIAccessible),                  \
          ValueTypeAndIsOptional(valueType, isOptional),                       \
          IsNonTransferable(isNonTransferable) {}                              \
    enum { IsScalarTriviallyDestroyable = false };                             \
    TypeLayoutEntry *                                                          \
    buildTypeLayoutEntry(IRGenModule &IGM, SILType T,                          \
                         bool useStructLayouts) const override {               \
      if (!useStructLayouts) {                                                 \
        return IGM.typeLayoutCache.getOrCreateTypeInfoBasedEntry(*this, T);    \
      }                                                                        \
      return IGM.typeLayoutCache.getOrCreateScalarEntry(                       \
          *this, T, ScalarKind::Nativeness##Name##Reference);                  \
    }                                                                          \
    llvm::Type *getScalarType() const {                                        \
      return ValueTypeAndIsOptional.getPointer();                              \
    }                                                                          \
    Address projectScalar(IRGenFunction &IGF, Address addr) const {            \
      return IGF.Builder.CreateElementBitCast(addr, getScalarType());          \
    }                                                                          \
    /* See HeapTypeInfo::getAtomicity. */                                      \
    Atomicity getAtomicity(Atomicity defaultAtomicity) const {                 \
      return IsNonTransferable ? Atomicity::NonAtomic : defaultAtomicity;      \
    }                                                                          \
    bool usesNonAtomicReferenceCounting() const override {                     \
      return IsNonTransferable;                                                \
    }                                                                          \
    void emitScalarRetain(IRGenFunction &IGF, llvm::Value *value,              \
                          Atomicity defaultAtomicity) const {                  \
      IGF.emit##Nativeness##Name##Retain(value,                                \
                                         getAtomicity(defaultAtomicity));      \
    }                                                                          \
    void emitScalarRelease(IRGenFunction &IGF, llvm::Value *value,             \
                           Atomicity defaultAtomicity) const {                 \
      IGF.emit##Nativeness##Name##Release(value,                               \
                                          getAtomicity(defaultAtomicity));     \
    }                                                                          \
    void emitScalarFixLifetime(IRGenFunction &IGF, llvm::Value *value) const { \
      IGF.emitFixLifetime(value);                                              \
    }                                                                          \
    unsigned getFixedExtraInhabitantCount(IRGenModule &IGM) const override {   \
      auto count = IGM.getReferenceStorageExtraInhabitantCount(                \
          ReferenceOwnership::Name, ReferenceCounting::Nativeness);            \
      return count - ValueTypeAndIsOptional.getInt();                          \
    }                                                                          \
    APInt getFixedExtraInhabitantValue(IRGenModule &IGM, unsigned bits,        \
                                       unsigned index) const override {        \
      return IGM.getReferenceStorageExtraInhabitantValue(                      \
          bits, index + ValueTypeAndIsOptional.getInt(),                       \
          ReferenceOwnership::Name, ReferenceCounting::Nativeness);            \
    }                                                                          \
    llvm::Value *getExtraInhabitantIndex(IRGenFunction &IGF, Address src,      \
                                         SILType T,                            \
                                         bool isOutlined) const override {     \
      return IGF.getReferenceStorageExtraInhabitantIndex(                      \
          src, ReferenceOwnership::Name, ReferenceCounting::Nativeness);       \
    }                                                                          \
    void storeExtraInhabitant(IRGenFunction &IGF, llvm::Value *index,          \
                              Address dest, SILType T,                         \
                              bool isOutlined) const override {                \
      return IGF.storeReferenceStorageExtraInhabitant(                         \
          index, dest, ReferenceOwnership::Name,                               \
          ReferenceCounting::Nativeness);                                      \
    }                                                                          \
    APInt getFixedExtraInhabitantMask(IRGenModule &IGM) const override {       \
      return IGM.getReferenceStorageExtraInhabitantMask(                       \
          ReferenceOwnership::Name, ReferenceCounting::Nativeness);            \
    }                                                                          \
    void printForAbstractTypeLayoutInfo(IRGenModule &IGM,                      \
                                        llvm::raw_ostream &OS,                 \
                                        unsigned indentation) const override { \
      printForAbstractTypeLayoutInfoBase(IGM, OS, indentation, this);          \
    }                                                                          \
    std::unique_ptr<SerializableHiddenTypeInfoRepresentation>                  \
    createSerializableHiddenTypeInfoRepresentation(                            \
        IRGenModule &) const override {                                        \
      unsupportedSerializableHiddenTypeInfoRepresentation();                   \
    }                                                                          \
  };

  // The nativeness of a reference storage type is a policy decision.
  // Please also see the related ALWAYS_NATIVE and SOMETIMES_UNKNOWN macros
  // later in this file that expand to the following boilerplate:
  //   TypeConverter::create##Name##StorageType
  NEVER_LOADABLE_CHECKED_REF_STORAGE_HELPER(Weak, Native)
  NEVER_LOADABLE_CHECKED_REF_STORAGE_HELPER(Weak, Unknown)
  NEVER_LOADABLE_CHECKED_REF_STORAGE_HELPER(Unowned, Unknown)
  ALWAYS_LOADABLE_CHECKED_REF_STORAGE_HELPER(Unowned, Native)
#undef NEVER_LOADABLE_CHECKED_REF_STORAGE_HELPER
#undef ALWAYS_LOADABLE_CHECKED_REF_STORAGE_HELPER

#define UNCHECKED_REF_STORAGE(Name, ...)                                     \
    class Name##ReferenceTypeInfo                                              \
        : public PODSingleScalarTypeInfo<Name##ReferenceTypeInfo,              \
                                         LoadableTypeInfo> {                   \
      bool IsOptional;                                                         \
                                                                               \
    public:                                                                    \
      Name##ReferenceTypeInfo(llvm::Type *type,                                \
                              const SpareBitVector &spareBits, Size size,      \
                              Alignment alignment, bool isOptional)            \
          : PODSingleScalarTypeInfo(type, size, spareBits, alignment),         \
            IsOptional(isOptional) {}                                          \
      /* Static types have the same spare bits as managed heap objects. */     \
      unsigned getFixedExtraInhabitantCount(IRGenModule &IGM) const override { \
        return getHeapObjectExtraInhabitantCount(IGM) - IsOptional;            \
      }                                                                        \
      APInt getFixedExtraInhabitantValue(IRGenModule &IGM, unsigned bits,      \
                                         unsigned index) const override {      \
        return getHeapObjectFixedExtraInhabitantValue(IGM, bits,               \
                                                      index + IsOptional, 0);  \
      }                                                                        \
      llvm::Value *getExtraInhabitantIndex(IRGenFunction &IGF, Address src,    \
                                           SILType T,                          \
                                           bool isOutlined) const override {   \
        return PointerInfo::forHeapObject(IGF.IGM)                             \
            .withNullable(IsNullable_t(IsOptional))                            \
            .getExtraInhabitantIndex(IGF, src);                                \
      }                                                                        \
      void storeExtraInhabitant(IRGenFunction &IGF, llvm::Value *index,        \
                                Address dest, SILType T,                       \
                                bool isOutlined) const override {              \
        return PointerInfo::forHeapObject(IGF.IGM)                             \
            .withNullable(IsNullable_t(IsOptional))                            \
            .storeExtraInhabitant(IGF, index, dest);                           \
      }                                                                        \
      void                                                                     \
      printForAbstractTypeLayoutInfo(IRGenModule &IGM, llvm::raw_ostream &OS,  \
                                     unsigned indentation) const override {    \
        printForAbstractTypeLayoutInfoBase(IGM, OS, indentation, this);        \
      }                                                                        \
      std::unique_ptr<SerializableHiddenTypeInfoRepresentation>                \
      createSerializableHiddenTypeInfoRepresentation(                          \
          IRGenModule &) const override {                                      \
        unsupportedSerializableHiddenTypeInfoRepresentation();                 \
      }                                                                        \
    };
#include "swift/AST/ReferenceStorage.def"
} // end anonymous namespace

/// Produce a constant to place in a metatype's isa field
/// corresponding to the given metadata kind.
static llvm::ConstantInt *getMetadataKind(IRGenModule &IGM,
                                          MetadataKind kind) {
  return llvm::ConstantInt::get(IGM.MetadataKindTy, uint32_t(kind));
}

/// Perform the layout required for a heap object.
HeapLayout::HeapLayout(IRGenModule &IGM, LayoutStrategy strategy,
                       ArrayRef<SILType> fieldTypes,
                       ArrayRef<const TypeInfo *> fieldTypeInfos,
                       llvm::StructType *typeToFill,
                       NecessaryBindings &&bindings, unsigned bindingsIndex)
    : StructLayout(IGM, /*type=*/std::nullopt, LayoutKind::HeapObject, strategy,
                   fieldTypeInfos, typeToFill),
      ElementTypes(fieldTypes.begin(), fieldTypes.end()),
      Bindings(std::move(bindings)), BindingsIndex(bindingsIndex) {
#ifndef NDEBUG
  assert(fieldTypeInfos.size() == fieldTypes.size()
         && "type infos don't match types");
  if (!Bindings.empty()) {
    assert(fieldTypeInfos.size() >= (bindingsIndex + 1) &&
           "no field for bindings");
    auto fixedBindingsField =
        dyn_cast<FixedTypeInfo>(fieldTypeInfos[bindingsIndex]);
    assert(fixedBindingsField
           && "bindings field is not fixed size");
    assert(fixedBindingsField->getFixedSize()
               == Bindings.getBufferSize(IGM)
           && fixedBindingsField->getFixedAlignment()
               == IGM.getPointerAlignment()
           && "bindings field doesn't fit bindings");
  }
#endif
}

static llvm::Value *calcInitOffset(swift::irgen::IRGenFunction &IGF,
                                   unsigned int i,
                                   const swift::irgen::HeapLayout &layout) {
  llvm::Value *offset = nullptr;
  if (i == 0) {
    auto startOffset = layout.getHeaderSize();
    offset = llvm::ConstantInt::get(IGF.IGM.SizeTy, startOffset.getValue());
    return offset;
  }
  auto &prevElt = layout.getElement(i - 1);
  auto prevType = layout.getElementTypes()[i - 1];
  // Start calculating offsets from the last fixed-offset field.
  Size lastFixedOffset = layout.getElement(i - 1).getByteOffsetDuringLayout();
  if (auto *fixedType = dyn_cast<FixedTypeInfo>(&prevElt.getType())) {
    // If the last fixed-offset field is also fixed-size, we can
    // statically compute the end of the fixed-offset fields.
    auto fixedEnd = lastFixedOffset + fixedType->getFixedSize();
    offset = llvm::ConstantInt::get(IGF.IGM.SizeTy, fixedEnd.getValue());
  } else {
    // Otherwise, we need to add the dynamic size to the fixed start
    // offset.
    offset = llvm::ConstantInt::get(IGF.IGM.SizeTy, lastFixedOffset.getValue());
    offset = IGF.Builder.CreateAdd(
        offset, prevElt.getType().getSize(IGF, prevType));
  }
  return offset;
}

HeapNonFixedOffsets::HeapNonFixedOffsets(IRGenFunction &IGF,
                                         const HeapLayout &layout) {
  if (!layout.isFixedLayout()) {
    // Calculate all the non-fixed layouts.
    // TODO: We could be lazier about this.
    llvm::Value *offset = nullptr;
    llvm::Value *totalAlign = llvm::ConstantInt::get(IGF.IGM.SizeTy,
                                         layout.getAlignment().getMaskValue());
    for (unsigned i : indices(layout.getElements())) {
      auto &elt = layout.getElement(i);
      auto eltTy = layout.getElementTypes()[i];
      switch (elt.getKind()) {
      case ElementLayout::Kind::InitialNonFixedSize:
        // Factor the non-fixed-size field's alignment into the total alignment.
        totalAlign = IGF.Builder.CreateOr(totalAlign,
                                    elt.getType().getAlignmentMask(IGF, eltTy));
        LLVM_FALLTHROUGH;
      case ElementLayout::Kind::Empty:
      case ElementLayout::Kind::EmptyTailAllocatedCType:
      case ElementLayout::Kind::Fixed:
        // Don't need to dynamically calculate this offset.
        Offsets.push_back(nullptr);
        break;
      
      case ElementLayout::Kind::NonFixed:
        // Start calculating non-fixed offsets from the end of the first fixed
        // field.
        if (!offset) {
          offset = calcInitOffset(IGF, i, layout);
        }
        
        // Round up to alignment to get the offset.
        auto alignMask = elt.getType().getAlignmentMask(IGF, eltTy);
        auto notAlignMask = IGF.Builder.CreateNot(alignMask);
        offset = IGF.Builder.CreateAdd(offset, alignMask);
        offset = IGF.Builder.CreateAnd(offset, notAlignMask);
        
        Offsets.push_back(offset);
        
        // Advance by the field's size to start the next field.
        offset = IGF.Builder.CreateAdd(offset,
                                       elt.getType().getSize(IGF, eltTy));
        totalAlign = IGF.Builder.CreateOr(totalAlign, alignMask);

        break;
      }
    }
    TotalSize = offset;
    TotalAlignMask = totalAlign;
  } else {
    TotalSize = layout.emitSize(IGF.IGM);
    TotalAlignMask = layout.emitAlignMask(IGF.IGM);
  }
}

void irgen::emitDeallocateHeapObject(IRGenFunction &IGF,
                                     llvm::Value *object,
                                     llvm::Value *size,
                                     llvm::Value *alignMask,
                                     std::optional<uint64_t> mallocTypeId) {
  if (mallocTypeId) {
    auto descriptorConst = llvm::ConstantInt::get(IGF.IGM.Int64Ty,
                                                  *mallocTypeId);
    emitDeallocateHeapObjectTyped(IGF, object, size, alignMask,
                                  descriptorConst);
    return;
  }
  // FIXME: We should call a fast deallocator for heap objects with
  // known size.
  IGF.Builder.CreateCall(IGF.IGM.getDeallocObjectFunctionPointer(),
                         {object, size, alignMask});
}

void irgen::emitDeallocateHeapObjectTyped(IRGenFunction &IGF,
                                          llvm::Value *object,
                                          llvm::Value *size,
                                          llvm::Value *alignMask,
                                          llvm::Value *typeDescriptor) {
  // FIXME: We should call a fast deallocator for heap objects with
  // known size.
  IGF.Builder.CreateCall(IGF.IGM.getDeallocObjectTypedFunctionPointer(),
                         {object, size, alignMask, typeDescriptor});
}

void emitDeallocateUninitializedHeapObjectTyped(IRGenFunction &IGF,
                                                llvm::Value *object,
                                                llvm::Value *size,
                                                llvm::Value *alignMask,
                                                llvm::Value *typeDescriptor) {
  IGF.Builder.CreateCall(
      IGF.IGM.getDeallocUninitializedObjectTypedFunctionPointer(),
      {object, size, alignMask, typeDescriptor});
}

void irgen::emitDeallocateUninitializedHeapObject(
    IRGenFunction &IGF, llvm::Value *object, llvm::Value *size,
    llvm::Value *alignMask, std::optional<uint64_t> mallocTypeId) {
  if (mallocTypeId) {
    auto descriptorConst = llvm::ConstantInt::get(IGF.IGM.Int64Ty,
                                                  *mallocTypeId);
    emitDeallocateUninitializedHeapObjectTyped(IGF, object, size, alignMask,
                                               descriptorConst);
    return;
  }
  IGF.Builder.CreateCall(IGF.IGM.getDeallocUninitializedObjectFunctionPointer(),
                         {object, size, alignMask});
}

void irgen::emitDeallocateClassInstance(IRGenFunction &IGF,
                                        llvm::Value *object,
                                        llvm::Value *size,
                                        llvm::Value *alignMask,
                                        std::optional<uint64_t> mallocTypeId) {
  if (mallocTypeId) {
    auto descriptorConst = llvm::ConstantInt::get(IGF.IGM.Int64Ty,
                                                  *mallocTypeId);
    return emitDeallocateClassInstanceTyped(IGF, object, size, alignMask,
                                            descriptorConst);
  }
  // FIXME: We should call a fast deallocator for heap objects with
  // known size.
  IGF.Builder.CreateCall(IGF.IGM.getDeallocClassInstanceFunctionPointer(),
                         {object, size, alignMask});
}

void irgen::emitDeallocateClassInstanceTyped(
    IRGenFunction &IGF, llvm::Value *object, llvm::Value *size,
    llvm::Value *alignMask, llvm::Value *typeDescriptor) {
  // FIXME: We should call a fast deallocator for heap objects with
  // known size.
  IGF.Builder.CreateCall(IGF.IGM.getDeallocClassInstanceTypedFunctionPointer(),
                         {object, size, alignMask, typeDescriptor});
}

void irgen::emitDeallocatePartialClassInstance(
    IRGenFunction &IGF, llvm::Value *object, llvm::Value *metadata,
    llvm::Value *size, llvm::Value *alignMask,
    std::optional<uint64_t> mallocTypeId) {
  if (mallocTypeId) {
    auto descriptorConst = llvm::ConstantInt::get(IGF.IGM.Int64Ty,
                                                  *mallocTypeId);
    return emitDeallocatePartialClassInstanceTyped(IGF, object, metadata, size,
                                                   alignMask, descriptorConst);
  }
  // FIXME: We should call a fast deallocator for heap objects with
  // known size.
  IGF.Builder.CreateCall(
      IGF.IGM.getDeallocPartialClassInstanceFunctionPointer(),
      {object, metadata, size, alignMask});
}

void irgen::emitDeallocatePartialClassInstanceTyped(
    IRGenFunction &IGF, llvm::Value *object, llvm::Value *metadata,
    llvm::Value *size, llvm::Value *alignMask, llvm::Value *typeDescriptor) {
  // FIXME: We should call a fast deallocator for heap objects with
  // known size.
  IGF.Builder.CreateCall(
      IGF.IGM.getDeallocPartialClassInstanceTypedFunctionPointer(),
      {object, metadata, size, alignMask, typeDescriptor});
}

/// Emit the code that terminates the program when an exactly-once closure
/// context is destroyed.
static void emitExactlyOnceClosureDestroyedTrap(IRGenFunction &IGF,
                                                llvm::Value *context) {
  // Use the runtime entry point if it is available to make debugging dropped
  // exactly-once closures easier.
  auto &IGM = IGF.IGM;
  if (!IGM.Context.LangOpts.hasFeature(Feature::Embedded) &&
      IGM.isOnceClosureDestroyedErrorFeatureAvailable()) {
    auto call = IGF.Builder.CreateCall(
        IGM.getOnceClosureDestroyedErrorFunctionPointer(), {context});
    call->setDoesNotThrow();
    IGF.Builder.CreateUnreachable();
    return;
  }

  IGF.emitTrap("Exactly-once closure was destroyed without being called",
               /*EmitUnreachable=*/true);
}

/// Returns the destructor that the context of every exactly-once closure in
/// this module has. Reaching this destructor indicates that the exactly-once
/// closure was dropped instead of called, violating its execution semantics.
///
/// This destructor implementation can be shared among all exactly once closures
/// since it doesn't depend on the layout of the closure context.
llvm::Function *IRGenModule::getExactlyOnceClosureDestructor() {
  if (ExactlyOnceClosureDestructor)
    return ExactlyOnceClosureDestructor;

  llvm::Function *fn = llvm::Function::Create(
      DeallocatingDtorTy, llvm::Function::InternalLinkage,
      "__swift_exactly_once_closure_destructor", &Module);
  auto attrs = constructInitialAttributes();
  addSwiftSelfAttributes(attrs, 0);
  fn->setAttributes(attrs);
  fn->setCallingConv(SwiftCC);

  IRGenFunction IGF(*this, fn);
  if (DebugInfo)
    DebugInfo->emitArtificialFunction(IGF, fn);

  emitExactlyOnceClosureDestroyedTrap(IGF, &*fn->arg_begin());

  ExactlyOnceClosureDestructor = fn;
  return fn;
}

bool irgen::isClosureContextDestroyedDirectly(IRGenModule &IGM,
                                              CanSILFunctionType fnType) {
  return fnType->isNoncopyable() &&
         IGM.Context.LangOpts.hasFeature(Feature::Embedded);
}

void irgen::emitDestroyEmbeddedNoncopyableClosureContext(IRGenFunction &IGF,
                                                         llvm::Value *context) {
  auto &IGM = IGF.IGM;
  assert(IGM.Context.LangOpts.hasFeature(Feature::Embedded));

  // A closure without captures can have a null context.
  if (isa<llvm::ConstantPointerNull>(context))
    return;

  // The helper is the same in every module, so the linker can pick any copy.
  llvm::Type *argTys[] = {IGM.RefCountedPtrTy};
  auto *helper = IGM.getOrCreateHelperFunction(
      "__swift_destroy_noncopyable_closure_context", IGM.VoidTy, argTys,
      [&](IRGenFunction &helperIGF) {
        auto &Builder = helperIGF.Builder;
        llvm::Value *object = &*helperIGF.CurFn->arg_begin();

        auto *destroyBB = helperIGF.createBasicBlock("destroy");
        auto *doneBB = helperIGF.createBasicBlock("done");
        auto *isNull = Builder.CreateIsNull(object);
        Builder.CreateCondBr(isNull, doneBB, destroyBB);

        // An Embedded heap object's metadata holds the destructor right after
        // the superclass pointer. Call it the way that the runtime does when
        // it releases the last reference, but don't touch the reference count:
        // the context belongs to the closure alone, and a stack-allocated one
        // must not be deallocated.
        Builder.emitBlock(destroyBB);
        Address metadataSlot(object, IGM.PtrTy, IGM.getPointerAlignment());
        llvm::Value *metadata = Builder.CreateLoad(metadataSlot);
        auto metadataAuthInfo = PointerAuthInfo::emit(
            helperIGF, IGM.getOptions().PointerAuth.EmbeddedHeapObjectMetadata,
            metadataSlot.getAddress(), PointerAuthEntity());
        if (metadataAuthInfo)
          metadata = emitPointerAuthAuth(helperIGF, metadata, metadataAuthInfo);
        auto destructorSlot = helperIGF.emitAddressAtOffset(
            metadata, Offset(IGM.getPointerSize()), IGM.PtrTy,
            IGM.getPointerAlignment());
        llvm::Value *destructor = Builder.CreateLoad(destructorSlot);
        auto destructorAuthInfo = PointerAuthInfo::emit(
            helperIGF, IGM.getOptions().PointerAuth.HeapDestructors,
            destructorSlot.getAddress(),
            PointerAuthEntity::Special::HeapDestructor);
        auto attrs = IGM.constructInitialAttributes();
        IGM.addSwiftSelfAttributes(attrs, 0);
        Signature signature(IGM.DeallocatingDtorTy, attrs, IGM.SwiftCC);
        auto destructorFn = FunctionPointer::createSigned(
            FunctionPointer::Kind::Function, destructor, destructorAuthInfo,
            signature);
        auto *call = Builder.CreateCall(destructorFn, {object});
        call->setDoesNotThrow();
        Builder.CreateBr(doneBB);

        Builder.emitBlock(doneBB);
        Builder.CreateRetVoid();
      },
      /*setIsNoInline=*/true);

  auto *call = IGF.Builder.CreateCallWithoutDbgLoc(
      cast<llvm::Function>(helper)->getFunctionType(), helper, {context});
  call->setDoesNotThrow();
}

/// Create the destructor function for a layout.
/// TODO: give this some reasonable name and possibly linkage.
static llvm::Function *createDtorFn(IRGenModule &IGM, const HeapLayout &layout,
                                    std::optional<uint64_t> mallocTypeId,
                                    const llvm::Twine &layoutName,
                                    const llvm::BitVector &unownedFields,
                                    bool isStackAllocated) {
  llvm::Function *fn = llvm::Function::Create(
      IGM.DeallocatingDtorTy, llvm::Function::InternalLinkage,
      "__swift_" + layoutName + "_destructor", &IGM.Module);
  auto attrs = IGM.constructInitialAttributes();
  IGM.addSwiftSelfAttributes(attrs, 0);
  fn->setAttributes(attrs);
  fn->setCallingConv(IGM.SwiftCC);

  IRGenFunction IGF(IGM, fn);
  if (IGM.DebugInfo)
    IGM.DebugInfo->emitArtificialFunction(IGF, fn);

  Address structAddr = layout.emitCastTo(IGF, &*fn->arg_begin());

  // Bind necessary bindings, if we have them.
  if (layout.hasBindings()) {
    // The type metadata bindings should be at a fixed offset, so we can pass
    // None for NonFixedOffsets. If we didn't, we'd have a chicken-egg problem.
    auto bindingsAddr = layout.getElement(layout.getBindingsIndex())
                            .project(IGF, structAddr, std::nullopt);
    layout.getBindings().restore(IGF, bindingsAddr, MetadataState::Complete);
  }

  // Figure out the non-fixed offsets.
  HeapNonFixedOffsets offsets(IGF, layout);

  // Destroy the fields.
  for (unsigned i : indices(layout.getElements())) {
    auto &field = layout.getElement(i);
    auto fieldTy = layout.getElementTypes()[i];
    if (field.isTriviallyDestroyable())
      continue;

    if (!unownedFields.empty() && unownedFields.test(i))
      continue;

    field.getType().destroy(
        IGF, field.project(IGF, structAddr, offsets), fieldTy,
        true /*Called from metadata constructors: must be outlined*/);
  }

  // The caller is responsible for deallocating the stack slot, destruction in
  // such cases is decoupled from deallocation.
  if (!isStackAllocated)
    emitDeallocateHeapObject(IGF, &*fn->arg_begin(), offsets.getSize(),
                             offsets.getAlignMask(), mallocTypeId);

  IGF.Builder.CreateRetVoid();

  return fn;
}

/// Create the size function for a layout.
/// TODO: give this some reasonable name and possibly linkage.
llvm::Constant *HeapLayout::createSizeFn(IRGenModule &IGM) const {
  llvm::Function *fn =
    llvm::Function::Create(IGM.DeallocatingDtorTy,
                           llvm::Function::PrivateLinkage,
                           "objectsize", &IGM.Module);
  fn->setAttributes(IGM.constructInitialAttributes());

  IRGenFunction IGF(IGM, fn);
  if (IGM.DebugInfo)
    IGM.DebugInfo->emitArtificialFunction(IGF, fn);

  // Ignore the object pointer; we aren't a dynamically-sized array,
  // so it's pointless.

  llvm::Value *size = emitSize(IGM);
  IGF.Builder.CreateRet(size);

  return fn;
}

static llvm::Constant *buildPrivateMetadata(IRGenModule &IGM,
                                            const HeapLayout &layout,
                                            llvm::Constant *dtorFn,
                                            llvm::Constant *captureDescriptor,
                                            MetadataKind kind) {
  // Build the fields of the private metadata.
  ConstantInitBuilder builder(IGM);

  // In embedded Swift, heap objects have a different, simple(r) layout:
  // superclass pointer + destructor.
  if (IGM.Context.LangOpts.hasFeature(Feature::Embedded)) {
    auto fields = builder.beginStruct();
    fields.addNullPointer(IGM.Int8PtrTy);
    fields.addSignedPointer(dtorFn,
                            IGM.getOptions().PointerAuth.HeapDestructors,
                            PointerAuthEntity::Special::HeapDestructor);

    llvm::GlobalVariable *var = fields.finishAndCreateGlobal(
        "metadata", IGM.getPointerAlignment(), /*constant*/ true,
        llvm::GlobalVariable::PrivateLinkage);
    return var;
  }

  auto fields = builder.beginStruct(IGM.FullBoxMetadataStructTy);

  fields.addSignedPointer(dtorFn, IGM.getOptions().PointerAuth.HeapDestructors,
                          PointerAuthEntity::Special::HeapDestructor);
  fields.addNullPointer(IGM.WitnessTablePtrTy);
  {
    auto kindStruct = fields.beginStruct(IGM.TypeMetadataStructTy);
    kindStruct.add(getMetadataKind(IGM, kind));
    kindStruct.finishAndAddTo(fields);
  }

  // Figure out the offset to the first element, which is necessary to be able
  // to polymorphically project as a generic box.
  auto elements = layout.getElements();
  Size offset;
  if (!elements.empty()
      && elements[0].getKind() == ElementLayout::Kind::Fixed)
    offset = elements[0].getByteOffset();
  else
    offset = Size(0);
  fields.addInt32(offset.getValue());

  fields.add(captureDescriptor);

  llvm::GlobalVariable *var =
    fields.finishAndCreateGlobal("metadata",
                                 IGM.getPointerAlignment(),
                                 /*constant*/ true,
                                 llvm::GlobalVariable::PrivateLinkage);

  llvm::Constant *indices[] = {
    llvm::ConstantInt::get(IGM.Int32Ty, 0),
    llvm::ConstantInt::get(IGM.Int32Ty, 2)
  };
  return llvm::ConstantExpr::getInBoundsGetElementPtr(var->getValueType(), var,
                                                      indices);
}

llvm::Constant *HeapLayout::getPrivateMetadata(
    IRGenModule &IGM, llvm::Constant *captureDescriptor,
    std::optional<uint64_t> mallocTypeId, const llvm::Twine &name,
    const llvm::BitVector &unownedFields, bool isStackAllocated,
    bool trapsOnDestroy) const {
  if (!privateMetadata) {
    llvm::Function *dtorFn;
    if (trapsOnDestroy) {
      dtorFn = IGM.getExactlyOnceClosureDestructor();
    } else {
      dtorFn = createDtorFn(IGM, *this, mallocTypeId, name, unownedFields,
                            isStackAllocated);
      privateDestructor = dtorFn;
    }
    privateMetadata = buildPrivateMetadata(
        IGM, *this, dtorFn, captureDescriptor, MetadataKind::HeapLocalVariable);
  }
  return privateMetadata;
}

std::optional<uint64_t>
HeapLayout::computeTypedMallocTypeDescriptor(IRGenModule &IGM) const {
  if (!isAlwaysFixedSize()) {
    return std::nullopt;
  }
  llvm::SmallVector<SILType> storageEntries;

  for (auto elType : ElementTypes) {
    if (!elType) {
      // FIXME: In partial function application, the bindings get stored as
      //        opaque storage with SILType(). Can we find a way to get a proper
      //        type mapping instead?
      return std::nullopt;
    }
    storageEntries.push_back(elType.getObjectType());
  }

  return ::computeTypedMallocTypeDescriptor(IGM, HeapHeaderKind::Swift,
                                            storageEntries);
}

/// Emit a static initializer that makes the runtime initialize the header of
/// the shared context of exactly-once closures.
static void emitExactlyOnceSharedContextInitializer(
    IRGenModule &IGM, llvm::GlobalVariable *context, llvm::Constant *metadata) {
  auto *fn = llvm::Function::Create(
      llvm::FunctionType::get(IGM.VoidTy, /*isVarArg=*/false),
      llvm::GlobalValue::PrivateLinkage,
      "__swift_exactly_once_closure_context_init", &IGM.Module);
  fn->setAttributes(IGM.constructInitialAttributes());
  fn->setCallingConv(IGM.DefaultCC);
  IGM.setColocateMetadataSection(fn);

  IRGenFunction IGF(IGM, fn);
  if (IGM.DebugInfo)
    IGM.DebugInfo->emitArtificialFunction(IGF, fn);

  /// swift_initStackObject sets the metadata and the ref-count field the way that
  /// the running runtime requires, and the object it initializes is never freed,
  /// so it is appropriate for an object that is not heap allocated.
  IGF.Builder.CreateCall(IGM.getInitStackObjectFunctionPointer(),
                         {metadata, context});
  IGF.Builder.CreateRetVoid();

  // Initialize the context before the C++ global constructors in this module
  // run, in case they use it. Global constructors in other object files might
  // still run first.
  IGM.addStaticInitializer(fn);
}

llvm::Constant *IRGenModule::getAddrOfExactlyOnceSharedContext() {
  if (ExactlyOnceSharedContext)
    return ExactlyOnceSharedContext;

  // Reuse the metadata that the contexts of exactly-once closures with
  // captures have, because it has the destructor that traps.
  HeapLayout layout(*this, LayoutStrategy::Optimal, {}, {});
  auto *metadata = layout.getPrivateMetadata(
      *this, llvm::ConstantPointerNull::get(CaptureDescriptorPtrTy),
      /*mallocTypeId=*/std::nullopt, "exactly_once_closure",
      /*unownedFields=*/{}, /*isStackAllocated=*/false,
      /*trapsOnDestroy=*/true);

  // A newer runtime might change the layout of the ref-count field. Run a
  // global ctor that will call into the runtime to initialize the object
  // with an appropriate ref-count value. In Embedded Swift the field can just
  // be initialized with a known value at compile time since the runtime is
  // linked statically.
  bool initializeAtLoad = !Context.LangOpts.hasFeature(Feature::Embedded);
  const uint64_t staticRefCount = initializeAtLoad ? 0 : 1;

  auto *initializer = llvm::ConstantStruct::get(
      RefCountedStructTy,
      {metadata, llvm::ConstantInt::get(IntPtrTy, staticRefCount)});
  auto *var =
      new llvm::GlobalVariable(Module, RefCountedStructTy, /*isConstant=*/false,
                               llvm::GlobalValue::InternalLinkage, initializer,
                               "__swift_exactly_once_closure_context");
  var->setAlignment(llvm::MaybeAlign(getPointerAlignment().getValue()));

  if (initializeAtLoad)
    emitExactlyOnceSharedContextInitializer(*this, var, metadata);
  ExactlyOnceSharedContext = var;
  return var;
}

llvm::Value *IRGenFunction::emitUnmanagedAlloc(
    const HeapLayout &layout, const llvm::Twine &name,
    llvm::Constant *captureDescriptor, const HeapNonFixedOffsets *offsets,
    bool trapsOnDestroy) {
  if (layout.isKnownEmpty()
      && layout.isTriviallyDestroyable()) {
    return IGM.RefCountedNull;
  }

  auto maybeDescriptor = layout.computeTypedMallocTypeDescriptor(IGM);
  llvm::Value *metadata = layout.getPrivateMetadata(
      IGM, captureDescriptor, maybeDescriptor, name, /*unownedFields=*/{},
      /*isStackAllocated=*/false, trapsOnDestroy);
  llvm::Value *size, *alignMask;
  if (offsets) {
    size = offsets->getSize();
    alignMask = offsets->getAlignMask();
  } else {
    size = layout.emitSize(IGM);
    alignMask = layout.emitAlignMask(IGM);
  }

  return emitAllocObjectCall(metadata, size, alignMask, maybeDescriptor, name);
}

namespace {
  class BuiltinNativeObjectTypeInfo
    : public HeapTypeInfo<BuiltinNativeObjectTypeInfo> {
    bool IsNonTransferable;

  public:
    void printForAbstractTypeLayoutInfo(
        IRGenModule &IGM, llvm::raw_ostream &OS,
        unsigned indentation) const override {
      printForAbstractTypeLayoutInfoBase(IGM, OS, indentation, this);
    }

    std::unique_ptr<SerializableHiddenTypeInfoRepresentation>
    createSerializableHiddenTypeInfoRepresentation(
        IRGenModule &) const override {
      unsupportedSerializableHiddenTypeInfoRepresentation();
    }

    BuiltinNativeObjectTypeInfo(llvm::PointerType *storage, Size size,
                                SpareBitVector spareBits, Alignment align,
                                bool isNonTransferable)
        : HeapTypeInfo(ReferenceCounting::Native, storage, size, spareBits,
                       align),
          IsNonTransferable(isNonTransferable) {}

    /// Builtin.NativeObject uses Swift native reference-counting.
    ReferenceCounting getReferenceCounting() const {
      return ReferenceCounting::Native;
    }

    bool isNonTransferable() const { return IsNonTransferable; }
  };
} // end anonymous namespace

const LoadableTypeInfo *
TypeConverter::convertBuiltinNativeObject(bool isNonTransferable) {
  return new BuiltinNativeObjectTypeInfo(
      IGM.RefCountedPtrTy, IGM.getPointerSize(), IGM.getHeapObjectSpareBits(),
      IGM.getPointerAlignment(), isNonTransferable);
}

unsigned IRGenModule::getReferenceStorageExtraInhabitantCount(
                                                ReferenceOwnership ownership,
                                                ReferenceCounting style) const {
  switch (style) {
  case ReferenceCounting::Native:
#define NEVER_LOADABLE_CHECKED_REF_STORAGE(Name, ...) \
    if (ownership == ReferenceOwnership::Name) \
      break;
#include "swift/AST/ReferenceStorage.def"
    if (ObjCInterop)
      break;
    return getHeapObjectExtraInhabitantCount(*this);
  case ReferenceCounting::Block:
  case ReferenceCounting::ObjC:
  case ReferenceCounting::None:
  case ReferenceCounting::Unknown:
  case ReferenceCounting::Custom:
    break;
  case ReferenceCounting::Bridge:
  case ReferenceCounting::Error:
    llvm_unreachable("Unsupported reference-counting style");
  }

  // The default behavior uses pointer semantics, therefore null is the only
  // extra inhabitant allowed.
  return 1;
}

SpareBitVector IRGenModule::getReferenceStorageSpareBits(
                                                ReferenceOwnership ownership,
                                                ReferenceCounting style) const {
  // We have to be conservative (even with native reference-counting) in order
  // to interoperate with code that might be working more generically with the
  // memory/type.
  switch (style) {
  case ReferenceCounting::Native:
#define NEVER_LOADABLE_CHECKED_REF_STORAGE(Name, ...) \
    if (ownership == ReferenceOwnership::Name) \
      break;
#include "swift/AST/ReferenceStorage.def"
    if (ObjCInterop)
      break;
    return getHeapObjectSpareBits();
  case ReferenceCounting::Block:
  case ReferenceCounting::ObjC:
  case ReferenceCounting::None:
  case ReferenceCounting::Custom:
  case ReferenceCounting::Unknown:
    break;
  case ReferenceCounting::Bridge:
  case ReferenceCounting::Error:
    llvm_unreachable("Unsupported reference-counting style");
  }

  // The default behavior uses pointer semantics.
  return SpareBitVector::getConstant(getPointerSize().getValueInBits(), false);
}

APInt IRGenModule::getReferenceStorageExtraInhabitantValue(unsigned bits,
                                                unsigned index,
                                                ReferenceOwnership ownership,
                                                ReferenceCounting style) const {
  // We have to be conservative (even with native reference-counting) in order
  // to interoperate with code that might be working more generically with the
  // memory/type.
  switch (style) {
  case ReferenceCounting::Native:
#define NEVER_LOADABLE_CHECKED_REF_STORAGE(Name, ...) \
    if (ownership == ReferenceOwnership::Name) \
      break;
#include "swift/AST/ReferenceStorage.def"
    if (ObjCInterop)
      break;
    return getHeapObjectFixedExtraInhabitantValue(*this, bits, index, 0);
  case ReferenceCounting::Block:
  case ReferenceCounting::ObjC:
  case ReferenceCounting::None:
  case ReferenceCounting::Custom:
  case ReferenceCounting::Unknown:
    break;
  case ReferenceCounting::Bridge:
  case ReferenceCounting::Error:
    llvm_unreachable("Unsupported reference-counting style");
  }

  // The default behavior allows for only one legal extra inhabitant, therefore
  // this must be the null pattern.
  assert(index == 0);
  return APInt(bits, 0);
}

APInt IRGenModule::getReferenceStorageExtraInhabitantMask(
                                                ReferenceOwnership ownership,
                                                ReferenceCounting style) const {
  switch (style) {
  case ReferenceCounting::Native:
  case ReferenceCounting::Block:
  case ReferenceCounting::ObjC:
  case ReferenceCounting::None:
  case ReferenceCounting::Custom:
  case ReferenceCounting::Unknown:
    break;
  case ReferenceCounting::Bridge:
  case ReferenceCounting::Error:
    llvm_unreachable("Unsupported reference-counting style");
  }
  return APInt::getAllOnes(getPointerSize().getValueInBits());
}

llvm::Value *IRGenFunction::getReferenceStorageExtraInhabitantIndex(Address src,
                                                   ReferenceOwnership ownership,
                                                   ReferenceCounting style) {
  switch (style) {
  case ReferenceCounting::Native:
    if (IGM.ObjCInterop)
      break;
    return getHeapObjectExtraInhabitantIndex(*this, src);
  case ReferenceCounting::Block:
  case ReferenceCounting::ObjC:
  case ReferenceCounting::None:
  case ReferenceCounting::Custom:
  case ReferenceCounting::Unknown:
    break;
  case ReferenceCounting::Bridge:
  case ReferenceCounting::Error:
    llvm_unreachable("Unsupported reference-counting style");
  }

  // The default behavior allows for only one legal extra inhabitant, therefore
  // this must be the null pattern.
  auto PtrTy =
#define CHECKED_REF_STORAGE(Name, ...) \
    ownership == ReferenceOwnership::Name ? IGM.Name##ReferencePtrTy :
#include "swift/AST/ReferenceStorage.def"
    nullptr;
  (void)PtrTy;
  assert(src.getAddress()->getType() == PtrTy);
  src = Builder.CreateStructGEP(src, 0, Size(0));
  llvm::Value *ptr = Builder.CreateLoad(src);
  llvm::Value *isNull = Builder.CreateIsNull(ptr);
  llvm::Value *result =
      Builder.CreateSelect(isNull, Builder.getInt32(0),
                           llvm::ConstantInt::getAllOnesValue(IGM.Int32Ty));
  return result;
}

void IRGenFunction::storeReferenceStorageExtraInhabitant(llvm::Value *index,
                                                   Address dest,
                                                   ReferenceOwnership ownership,
                                                   ReferenceCounting style) {
  switch (style) {
  case ReferenceCounting::Native:
    if (IGM.ObjCInterop)
      break;
    return storeHeapObjectExtraInhabitant(*this, index, dest);
  case ReferenceCounting::Block:
  case ReferenceCounting::ObjC:
  case ReferenceCounting::None:
  case ReferenceCounting::Custom:
  case ReferenceCounting::Unknown:
    break;
  case ReferenceCounting::Bridge:
  case ReferenceCounting::Error:
    llvm_unreachable("Unsupported reference-counting style");
  }

  // The default behavior allows for only one legal extra inhabitant, therefore
  // this must be the null pattern.
  auto PtrTy =
#define CHECKED_REF_STORAGE(Name, ...) \
    ownership == ReferenceOwnership::Name ? IGM.Name##ReferencePtrTy :
#include "swift/AST/ReferenceStorage.def"
    nullptr;
  (void)PtrTy;
  assert(dest.getAddress()->getType() == PtrTy);
  dest = Builder.CreateStructGEP(dest, 0, Size(0));
  llvm::Value *null = llvm::ConstantPointerNull::get(IGM.RefCountedPtrTy);
  Builder.CreateStore(null, dest);
}

#define SOMETIMES_UNKNOWN(Name)                                                \
  const TypeInfo *TypeConverter::create##Name##StorageType(                    \
      llvm::Type *valueType, ReferenceCounting style, bool isOptional,         \
      bool isNonTransferable) {                                                \
    auto &&spareBits =                                                         \
        IGM.getReferenceStorageSpareBits(ReferenceOwnership::Name, style);     \
    switch (style) {                                                           \
    case ReferenceCounting::Native:                                            \
      return new Native##Name##ReferenceTypeInfo(                              \
          valueType, IGM.Name##ReferenceStructTy, IGM.getPointerSize(),        \
          IGM.getPointerAlignment(), std::move(spareBits), isOptional,         \
          isNonTransferable);                                                  \
    case ReferenceCounting::ObjC:                                              \
    case ReferenceCounting::None:                                              \
    case ReferenceCounting::Custom:                                            \
    case ReferenceCounting::Block:                                             \
    case ReferenceCounting::Unknown:                                           \
      return new Unknown##Name##ReferenceTypeInfo(                             \
          valueType, IGM.Name##ReferenceStructTy, IGM.getPointerSize(),        \
          IGM.getPointerAlignment(), std::move(spareBits), isOptional,         \
          isNonTransferable);                                                  \
    case ReferenceCounting::Bridge:                                            \
    case ReferenceCounting::Error:                                             \
      llvm_unreachable("not supported!");                                      \
    }                                                                          \
    llvm_unreachable("bad reference-counting style");                          \
  }
#define ALWAYS_NATIVE(Name)                                                    \
  const TypeInfo *TypeConverter::create##Name##StorageType(                    \
      llvm::Type *valueType, ReferenceCounting style, bool isOptional,         \
      bool isNonTransferable) {                                                \
    assert(style == ReferenceCounting::Native);                                \
    auto &&spareBits = IGM.getReferenceStorageSpareBits(                       \
        ReferenceOwnership::Name, ReferenceCounting::Native);                  \
    return new Native##Name##ReferenceTypeInfo(                                \
        valueType, IGM.Name##ReferencePtrTy->getElementType(),                 \
        IGM.getPointerSize(), IGM.getPointerAlignment(), std::move(spareBits), \
        isOptional, isNonTransferable);                                        \
  }

  // Always native versus "sometimes unknown" reference storage type policy:
  SOMETIMES_UNKNOWN(Weak)
  SOMETIMES_UNKNOWN(Unowned)
#undef SOMETIMES_UNKNOWN
#undef ALWAYS_NATIVE

#define CHECKED_REF_STORAGE(Name, ...) \
  static_assert(&TypeConverter::create##Name##StorageType != nullptr, \
    "Missing reference storage type converter helper constructor");
#define UNCHECKED_REF_STORAGE(Name, ...) \
  const TypeInfo * \
  TypeConverter::create##Name##StorageType(llvm::Type *valueType, \
                                           ReferenceCounting style, \
                                           bool isOptional) { \
    (void)style; /* unused */ \
    return new Name##ReferenceTypeInfo(valueType, \
                                       IGM.getHeapObjectSpareBits(), \
                                       IGM.getPointerSize(), \
                                       IGM.getPointerAlignment(), \
                                       isOptional); \
  }
#include "swift/AST/ReferenceStorage.def"

/// Does the given value superficially not require reference-counting?
static bool doesNotRequireRefCounting(llvm::Value *value) {
  // Constants never require reference-counting.
  return isa<llvm::ConstantPointerNull>(value);
}

/// Emit a unary call to perform a ref-counting operation.
///
/// \param fn - expected signature 'void (T)' or 'T (T)'
static void emitUnaryRefCountCall(IRGenFunction &IGF,
                                  llvm::Constant *fn,
                                  llvm::Value *value) {
  auto fun = cast<llvm::Function>(fn);
  auto cc = fun->getCallingConv();

  // Instead of casting the input, we cast the function type.
  // This tends to produce less IR, but might be evil.
  auto fnType = cast<llvm::FunctionType>(fun->getValueType());
  if (value->getType() != fnType->getParamType(0)) {
    auto resultTy = fnType->getReturnType() == IGF.IGM.VoidTy
                        ? IGF.IGM.VoidTy
                        : value->getType();
    fnType = llvm::FunctionType::get(resultTy, value->getType(), false);
    fn = llvm::ConstantExpr::getBitCast(fn, IGF.IGM.PtrTy);
  }

  // Emit the call.
  llvm::CallInst *call = IGF.Builder.CreateCallWithoutDbgLoc(fnType, fn, value);
  if (fun && fun->hasParamAttribute(0, llvm::Attribute::Returned))
    call->addParamAttr(0, llvm::Attribute::Returned);
  call->setCallingConv(cc);
  call->setDoesNotThrow();
}

/// Emit a copy-like call to perform a ref-counting operation.
///
/// \param fn - expected signature 'void (T, T)' or 'T (T, T)'
static void emitCopyLikeCall(IRGenFunction &IGF,
                             llvm::Constant *fn,
                             llvm::Value *dest,
                             llvm::Value *src) {
  assert(dest->getType() == src->getType() &&
         "type mismatch in binary refcounting operation");

  auto fun = cast<llvm::Function>(fn);
  auto cc = fun->getCallingConv();

  // Instead of casting the inputs, we cast the function type.
  // This tends to produce less IR, but might be evil.
  auto fnType = cast<llvm::FunctionType>(fun->getValueType());
  if (dest->getType() != fnType->getParamType(0)) {
    llvm::Type *paramTypes[] = { dest->getType(), dest->getType() };
    auto resultTy = fnType->getReturnType() == IGF.IGM.VoidTy ? IGF.IGM.VoidTy
                                                              : dest->getType();
    fnType = llvm::FunctionType::get(resultTy, paramTypes, false);
    fn = llvm::ConstantExpr::getBitCast(fn, IGF.IGM.PtrTy);
  }

  // Emit the call.
  llvm::CallInst *call =
      IGF.Builder.CreateCallWithoutDbgLoc(fnType, fn, {dest, src});
  if (fun && fun->hasParamAttribute(0, llvm::Attribute::Returned))
    call->addParamAttr(0, llvm::Attribute::Returned);
  call->setCallingConv(cc);
  call->setDoesNotThrow();
}

/// Emit a call to a function with a loadWeak-like signature.
///
/// \param fn - expected signature 'T (Weak*)'
static llvm::Value *emitLoadWeakLikeCall(IRGenFunction &IGF,
                                         llvm::Constant *fn,
                                         llvm::Value *addr,
                                         llvm::Type *resultType) {
  assert((addr->getType() == IGF.IGM.WeakReferencePtrTy ||
          addr->getType() == IGF.IGM.UnownedReferencePtrTy) &&
         "address is not of a weak or unowned reference");

  auto fun = cast<llvm::Function>(fn);
  auto cc = fun->getCallingConv();

  // Instead of casting the output, we cast the function type.
  // This tends to produce less IR, but might be evil.
  auto fnType = cast<llvm::FunctionType>(fun->getValueType());
  if (resultType != fnType->getReturnType()) {
    llvm::Type *paramTypes[] = { addr->getType() };
    fnType = llvm::FunctionType::get(resultType, paramTypes, false);
    fn = llvm::ConstantExpr::getBitCast(fn, IGF.IGM.PtrTy);
  }

  // Emit the call.
  llvm::CallInst *call = IGF.Builder.CreateCallWithoutDbgLoc(fnType, fn, addr);
  call->setCallingConv(cc);
  call->setDoesNotThrow();

  return call;
}

/// Emit a call to a function with a storeWeak-like signature.
///
/// \param fn - expected signature 'void (Weak*, T)' or 'Weak* (Weak*, T)'
static void emitStoreWeakLikeCall(IRGenFunction &IGF,
                                  llvm::Constant *fn,
                                  llvm::Value *addr,
                                  llvm::Value *value) {
  assert((addr->getType() == IGF.IGM.WeakReferencePtrTy ||
          addr->getType() == IGF.IGM.UnownedReferencePtrTy) &&
         "address is not of a weak or unowned reference");

  auto fun = cast<llvm::Function>(fn);
  auto cc = fun->getCallingConv();

  // Instead of casting the inputs, we cast the function type.
  // This tends to produce less IR, but might be evil.
  auto fnType = cast<llvm::FunctionType>(fun->getValueType());
  if (value->getType() != fnType->getParamType(1)) {
    llvm::Type *paramTypes[] = { addr->getType(), value->getType() };
    auto resultTy = fnType->getReturnType() == IGF.IGM.VoidTy ? IGF.IGM.VoidTy
                                                              : addr->getType();
    fnType = llvm::FunctionType::get(resultTy, paramTypes, false);
    fn = llvm::ConstantExpr::getBitCast(fn, IGF.IGM.PtrTy);
  }

  // Emit the call.
  llvm::CallInst *call =
      IGF.Builder.CreateCallWithoutDbgLoc(fnType, fn, {addr, value});
  if (fun && fun->hasParamAttribute(0, llvm::Attribute::Returned))
    call->addParamAttr(0, llvm::Attribute::Returned);
  call->setCallingConv(cc);
  call->setDoesNotThrow();
}

/// Emit a call to swift_retain.
void IRGenFunction::emitNativeStrongRetain(llvm::Value *value,
                                           Atomicity atomicity) {
  if (doesNotRequireRefCounting(value))
    return;

  // Make sure the input pointer is the right type.
  if (value->getType() != IGM.RefCountedPtrTy)
    value = Builder.CreateBitCast(value, IGM.RefCountedPtrTy);

  // Emit the call.
  FunctionPointer function;
  if (atomicity == Atomicity::Atomic &&
      IGM.TargetInfo.HasSwiftSwiftDirectRuntimeLibrary &&
      getOptions().EnableSwiftDirectRetainRelease)
    function = IGM.getNativeStrongRetainDirectFunctionPointer();
  else if (atomicity == Atomicity::Atomic)
    function = IGM.getNativeStrongRetainFunctionPointer();
  else
    function = IGM.getNativeNonAtomicStrongRetainFunctionPointer();
  llvm::CallInst *call = Builder.CreateCall(function, value);
  call->setDoesNotThrow();
  call->addParamAttr(0, llvm::Attribute::Returned);
}

/// Emit a store of a live value to the given retaining variable.
void IRGenFunction::emitNativeStrongAssign(llvm::Value *newValue,
                                           Address address) {
  // Pull the old value out of the address.
  llvm::Value *oldValue = Builder.CreateLoad(address);

  // We assume the new value is already retained.
  Builder.CreateStore(newValue, address);

  // Release the old value.
  emitNativeStrongRelease(oldValue, getDefaultAtomicity());
}

/// Emit an initialize of a live value to the given retaining variable.
void IRGenFunction::emitNativeStrongInit(llvm::Value *newValue,
                                         Address address) {
  // We assume the new value is already retained.
  Builder.CreateStore(newValue, address);
}

/// Emit a release of a live value with the given refcounting implementation.
void IRGenFunction::emitStrongRelease(llvm::Value *value,
                                      ReferenceCounting refcounting,
                                      Atomicity atomicity) {
  switch (refcounting) {
  case ReferenceCounting::Native:
    return emitNativeStrongRelease(value, atomicity);
  case ReferenceCounting::ObjC:
    return emitObjCStrongRelease(value);
  case ReferenceCounting::Block:
    return emitBlockRelease(value);
  case ReferenceCounting::Unknown:
    return emitUnknownStrongRelease(value, atomicity);
  case ReferenceCounting::Bridge:
    return emitBridgeStrongRelease(value, atomicity);
  case ReferenceCounting::Error:
    return emitErrorStrongRelease(value);
  case ReferenceCounting::Custom:
    llvm_unreachable("Ref counting should be handled in TypeInfo.");
  case ReferenceCounting::None:
    return; // This is a no-op if we don't have any ref-counting.
  }
}

void IRGenFunction::emitStrongRetain(llvm::Value *value,
                                     ReferenceCounting refcounting,
                                     Atomicity atomicity) {
  switch (refcounting) {
  case ReferenceCounting::Native:
    emitNativeStrongRetain(value, atomicity);
    return;
  case ReferenceCounting::Bridge:
    emitBridgeStrongRetain(value, atomicity);
    return;
  case ReferenceCounting::ObjC:
    emitObjCStrongRetain(value);
    return;
  case ReferenceCounting::Block:
    emitBlockCopyCall(value);
    return;
  case ReferenceCounting::Unknown:
    emitUnknownStrongRetain(value, atomicity);
    return;
  case ReferenceCounting::Error:
    emitErrorStrongRetain(value);
    return;
  case ReferenceCounting::Custom:
    llvm_unreachable("Ref counting should be handled in TypeInfo.");
  case ReferenceCounting::None:
    return; // This is a no-op if we don't have any ref-counting.
  }
}

llvm::Type *IRGenModule::getReferenceType(ReferenceCounting refcounting) {
  switch (refcounting) {
  case ReferenceCounting::Native:
    return RefCountedPtrTy;
  case ReferenceCounting::Bridge:
    return BridgeObjectPtrTy;
  case ReferenceCounting::ObjC:
    return ObjCPtrTy;
  case ReferenceCounting::Block:
    return ObjCBlockPtrTy;
  case ReferenceCounting::Unknown:
    return UnknownRefCountedPtrTy;
  case ReferenceCounting::Error:
    return ErrorPtrTy;
  case ReferenceCounting::Custom:
  case ReferenceCounting::None:
    return OpaquePtrTy;
  }

  llvm_unreachable("Not a valid ReferenceCounting.");
}

#define DEFINE_BINARY_OPERATION(KIND, RESULT, TYPE1, TYPE2)                    \
  RESULT IRGenFunction::emit##KIND(TYPE1 val1, TYPE2 val2,                     \
                                   ReferenceCounting style) {                  \
    switch (style) {                                                           \
    case ReferenceCounting::Native:                                            \
      return emitNative##KIND(val1, val2);                                     \
    case ReferenceCounting::ObjC:                                              \
    case ReferenceCounting::Unknown:                                           \
      return emitUnknown##KIND(val1, val2);                                    \
    case ReferenceCounting::Bridge:                                            \
    case ReferenceCounting::Block:                                             \
    case ReferenceCounting::Error:                                             \
    case ReferenceCounting::Custom:                                            \
    case ReferenceCounting::None:                                              \
      llvm_unreachable("unsupported reference kind with reference storage");   \
    }                                                                          \
    llvm_unreachable("bad refcounting style");                                 \
  }

#define DEFINE_UNARY_OPERATION(KIND, RESULT, TYPE1)                            \
  RESULT IRGenFunction::emit##KIND(TYPE1 val1, ReferenceCounting style) {      \
    switch (style) {                                                           \
    case ReferenceCounting::Native:                                            \
      return emitNative##KIND(val1);                                           \
    case ReferenceCounting::ObjC:                                              \
    case ReferenceCounting::Unknown:                                           \
      return emitUnknown##KIND(val1);                                          \
    case ReferenceCounting::Bridge:                                            \
    case ReferenceCounting::Block:                                             \
    case ReferenceCounting::Error:                                             \
    case ReferenceCounting::Custom:                                            \
    case ReferenceCounting::None:                                              \
      llvm_unreachable("unsupported reference kind with reference storage");   \
    }                                                                          \
    llvm_unreachable("bad refcounting style");                                 \
  }

#define NEVER_OR_SOMETIMES_LOADABLE_CHECKED_REF_STORAGE(Name, ...) \
  DEFINE_BINARY_OPERATION(Name##CopyInit, void, Address, Address) \
  DEFINE_BINARY_OPERATION(Name##TakeInit, void, Address, Address) \
  DEFINE_BINARY_OPERATION(Name##CopyAssign, void, Address, Address) \
  DEFINE_BINARY_OPERATION(Name##TakeAssign, void, Address, Address) \
  DEFINE_BINARY_OPERATION(Name##Init, void, llvm::Value *, Address) \
  DEFINE_BINARY_OPERATION(Name##Assign, void, llvm::Value *, Address) \
  DEFINE_BINARY_OPERATION(Name##LoadStrong, llvm::Value *, Address,llvm::Type*)\
  DEFINE_BINARY_OPERATION(Name##TakeStrong, llvm::Value *, Address,llvm::Type*)\
  DEFINE_UNARY_OPERATION(Name##Destroy, void, Address)
#include "swift/AST/ReferenceStorage.def"


#undef DEFINE_UNARY_OPERATION
#undef DEFINE_BINARY_OPERATION

#define SOMETIMES_LOADABLE_CHECKED_REF_STORAGE(Name, name, ...) \
  void IRGenFunction::emit##Name##Retain(llvm::Value *value, \
                                        ReferenceCounting style, \
                                        Atomicity atomicity) { \
    assert(style == ReferenceCounting::Native && \
           "only native references support scalar reference-counting"); \
    emitNative##Name##Retain(value, atomicity); \
  } \
  void IRGenFunction::emit##Name##Release(llvm::Value *value, \
                                         ReferenceCounting style, \
                                         Atomicity atomicity) { \
    assert(style == ReferenceCounting::Native && \
           "only native references support scalar reference-counting"); \
    emitNative##Name##Release(value, atomicity); \
  } \
  void IRGenFunction::emitStrongRetain##Name(llvm::Value *value, \
                                              ReferenceCounting style, \
                                              Atomicity atomicity) { \
    assert(style == ReferenceCounting::Native && \
           "only native references support scalar reference-counting"); \
    emitNativeStrongRetain##Name(value, atomicity); \
  } \
  void IRGenFunction::emitStrongRetainAnd##Name##Release(llvm::Value *value, \
                                                        ReferenceCounting style, \
                                                        Atomicity atomicity) { \
    assert(style == ReferenceCounting::Native && \
           "only native references support scalar reference-counting"); \
    emitNativeStrongRetainAnd##Name##Release(value, atomicity); \
  } \
  void IRGenFunction::emitNative##Name##Init(llvm::Value *value, \
                                            Address dest) { \
    value = Builder.CreateBitCast(value, IGM.RefCountedPtrTy); \
    dest = Builder.CreateStructGEP(dest, 0, Size(0)); \
    Builder.CreateStore(value, dest); \
    emitNative##Name##Retain(value, getDefaultAtomicity()); \
  } \
  void IRGenFunction::emitNative##Name##Assign(llvm::Value *value, \
                                              Address dest) { \
    value = Builder.CreateBitCast(value, IGM.RefCountedPtrTy); \
    dest = Builder.CreateStructGEP(dest, 0, Size(0)); \
    auto oldValue = Builder.CreateLoad(dest); \
    Builder.CreateStore(value, dest); \
    emitNative##Name##Retain(value, getDefaultAtomicity()); \
    emitNative##Name##Release(oldValue, getDefaultAtomicity()); \
  } \
  llvm::Value *IRGenFunction::emitNative##Name##LoadStrong(Address src, \
                                                          llvm::Type *type) { \
    src = Builder.CreateStructGEP(src, 0, Size(0)); \
    llvm::Value *value = Builder.CreateLoad(src); \
    value = Builder.CreateBitCast(value, type); \
    emitNativeStrongRetain##Name(value, getDefaultAtomicity()); \
    return value; \
  } \
  llvm::Value *IRGenFunction::emitNative##Name##TakeStrong(Address src, \
                                                          llvm::Type *type) { \
    src = Builder.CreateStructGEP(src, 0, Size(0)); \
    llvm::Value *value = Builder.CreateLoad(src); \
    value = Builder.CreateBitCast(value, type); \
    emitNativeStrongRetainAnd##Name##Release(value, getDefaultAtomicity()); \
    return value; \
  } \
  void IRGenFunction::emitNative##Name##Destroy(Address ref) { \
    ref = Builder.CreateStructGEP(ref, 0, Size(0)); \
    llvm::Value *value = Builder.CreateLoad(ref); \
    emitNative##Name##Release(value, getDefaultAtomicity()); \
  } \
  void IRGenFunction::emitNative##Name##CopyInit(Address dest, Address src) { \
    src = Builder.CreateStructGEP(src, 0, Size(0)); \
    dest = Builder.CreateStructGEP(dest, 0, Size(0)); \
    llvm::Value *newValue = Builder.CreateLoad(src); \
    Builder.CreateStore(newValue, dest); \
    emitNative##Name##Retain(newValue, getDefaultAtomicity()); \
  } \
  void IRGenFunction::emitNative##Name##TakeInit(Address dest, Address src) { \
    src = Builder.CreateStructGEP(src, 0, Size(0)); \
    dest = Builder.CreateStructGEP(dest, 0, Size(0)); \
    llvm::Value *newValue = Builder.CreateLoad(src); \
    Builder.CreateStore(newValue, dest); \
  } \
  void IRGenFunction::emitNative##Name##CopyAssign(Address dest, Address src) { \
    src = Builder.CreateStructGEP(src, 0, Size(0)); \
    dest = Builder.CreateStructGEP(dest, 0, Size(0)); \
    llvm::Value *newValue = Builder.CreateLoad(src); \
    llvm::Value *oldValue = Builder.CreateLoad(dest); \
    Builder.CreateStore(newValue, dest); \
    emitNative##Name##Retain(newValue, getDefaultAtomicity()); \
    emitNative##Name##Release(oldValue, getDefaultAtomicity()); \
  } \
  void IRGenFunction::emitNative##Name##TakeAssign(Address dest, Address src) { \
    src = Builder.CreateStructGEP(src, 0, Size(0)); \
    dest = Builder.CreateStructGEP(dest, 0, Size(0)); \
    llvm::Value *newValue = Builder.CreateLoad(src); \
    llvm::Value *oldValue = Builder.CreateLoad(dest); \
    Builder.CreateStore(newValue, dest); \
    emitNative##Name##Release(oldValue, getDefaultAtomicity()); \
  }
#include "swift/AST/ReferenceStorage.def"

/// Emit a release of a live value.
void IRGenFunction::emitNativeStrongRelease(llvm::Value *value,
                                            Atomicity atomicity) {
  if (doesNotRequireRefCounting(value))
    return;
  llvm::Constant *function;
  if (atomicity == Atomicity::Atomic &&
      IGM.TargetInfo.HasSwiftSwiftDirectRuntimeLibrary &&
      getOptions().EnableSwiftDirectRetainRelease)
    function = IGM.getNativeStrongReleaseDirectFn();
  else if (atomicity == Atomicity::Atomic)
    function = IGM.getNativeStrongReleaseFn();
  else
    function = IGM.getNativeNonAtomicStrongReleaseFn();
  emitUnaryRefCountCall(*this, function, value);
}

void IRGenFunction::emitReleaseBox(llvm::Value *value) {
  if (doesNotRequireRefCounting(value))
    return;
  emitUnaryRefCountCall(*this, IGM.getReleaseBoxFn(), value);
}

void IRGenFunction::emitReleaseBoxTyped(llvm::Value *value,
                                        llvm::Value *typeDescriptor) {
  if (doesNotRequireRefCounting(value))
    return;
  auto *call = Builder.CreateCall(IGM.getReleaseBoxTypedFunctionPointer(),
                                  {value, typeDescriptor});
  call->setCallingConv(IGM.DefaultCC);
  call->addFnAttr(llvm::Attribute::NoUnwind);
}

void IRGenFunction::emitNativeSetDeallocating(llvm::Value *value) {
  if (doesNotRequireRefCounting(value)) return;
  emitUnaryRefCountCall(*this, IGM.getNativeSetDeallocatingFn(), value);
}

llvm::Constant *IRGenModule::getFixLifetimeFn() {
  if (FixLifetimeFn)
    return FixLifetimeFn;
  
  // Generate a private stub function for the LLVM ARC optimizer to recognize.
  auto fixLifetimeTy = llvm::FunctionType::get(VoidTy, RefCountedPtrTy,
                                               /*isVarArg*/ false);
  auto fixLifetime = llvm::Function::Create(fixLifetimeTy,
                                         llvm::GlobalValue::PrivateLinkage,
                                         "__swift_fixLifetime",
                                         &Module);
  assert(fixLifetime->getName() == "__swift_fixLifetime"
         && "fixLifetime symbol name got mangled?!");
  // Don't inline the function, so it stays as a signal to the ARC passes.
  // The ARC passes will remove references to the function when they're
  // no longer needed.
  fixLifetime->addFnAttr(llvm::Attribute::NoInline);

  // Give the function an empty body.
  auto entry = llvm::BasicBlock::Create(getLLVMContext(), "", fixLifetime);
  llvm::ReturnInst::Create(getLLVMContext(), entry);
  
  FixLifetimeFn = fixLifetime;
  return fixLifetime;
}

FunctionPointer IRGenModule::getFixedClassInitializationFn() {
  if (FixedClassInitializationFn)
    return *FixedClassInitializationFn;
  
  // If ObjC interop is disabled, we don't need to do fixed class
  // initialization.
  FunctionPointer fn;
  if (ObjCInterop) {
    // In new enough ObjC runtimes, objc_opt_self provides a direct fast path
    // to realize a class.
    if (getAvailabilityRange().isContainedIn(
            Context.getSwift51Availability())) {
      fn = getObjCOptSelfFunctionPointer();
    }
    // Otherwise, the Swift runtime always provides a `get
    else {
      fn = getGetInitializedObjCClassFunctionPointer();
    }
  }

  FixedClassInitializationFn = fn;
  return fn;
}

/// Fix the lifetime of a live value. This communicates to the LLVM level ARC
/// optimizer not to touch this value.
void IRGenFunction::emitFixLifetime(llvm::Value *value) {
  // If we aren't running the LLVM ARC optimizer, we don't need to emit this.
  if (!IGM.IRGen.Opts.shouldOptimize() ||
      IGM.IRGen.Opts.DisableSwiftSpecificLLVMOptzns)
    return;
  if (doesNotRequireRefCounting(value)) return;
  emitUnaryRefCountCall(*this, IGM.getFixLifetimeFn(), value);
}

void IRGenFunction::emitUnknownStrongRetain(llvm::Value *value,
                                            Atomicity atomicity) {
  if (doesNotRequireRefCounting(value))
    return;
  emitUnaryRefCountCall(*this,
                        (atomicity == Atomicity::Atomic)
                            ? IGM.getUnknownObjectRetainFn()
                            : IGM.getNonAtomicUnknownObjectRetainFn(),
                        value);
}

void IRGenFunction::emitUnknownStrongRelease(llvm::Value *value,
                                             Atomicity atomicity) {
  if (doesNotRequireRefCounting(value))
    return;
  emitUnaryRefCountCall(*this,
                        (atomicity == Atomicity::Atomic)
                            ? IGM.getUnknownObjectReleaseFn()
                            : IGM.getNonAtomicUnknownObjectReleaseFn(),
                        value);
}

void IRGenFunction::emitBridgeStrongRetain(llvm::Value *value,
                                           Atomicity atomicity) {
  llvm::Constant *function;
  if (atomicity == Atomicity::Atomic &&
      IGM.TargetInfo.HasSwiftSwiftDirectRuntimeLibrary &&
      getOptions().EnableSwiftDirectRetainRelease)
    function = IGM.getBridgeObjectStrongRetainDirectFn();
  else if (atomicity == Atomicity::Atomic)
    function = IGM.getBridgeObjectStrongRetainFn();
  else
    function = IGM.getNonAtomicBridgeObjectStrongRetainFn();
  emitUnaryRefCountCall(*this, function, value);
}

void IRGenFunction::emitBridgeStrongRelease(llvm::Value *value,
                                            Atomicity atomicity) {
  llvm::Constant *function;
  if (atomicity == Atomicity::Atomic &&
      IGM.TargetInfo.HasSwiftSwiftDirectRuntimeLibrary &&
      getOptions().EnableSwiftDirectRetainRelease)
    function = IGM.getBridgeObjectStrongReleaseDirectFn();
  else if (atomicity == Atomicity::Atomic)
    function = IGM.getBridgeObjectStrongReleaseFn();
  else
    function = IGM.getNonAtomicBridgeObjectStrongReleaseFn();
  emitUnaryRefCountCall(*this, function, value);
}

void IRGenFunction::emitErrorStrongRetain(llvm::Value *value) {
  emitUnaryRefCountCall(*this, IGM.getErrorStrongRetainFn(), value);
}

void IRGenFunction::emitErrorStrongRelease(llvm::Value *value) {
  emitUnaryRefCountCall(*this, IGM.getErrorStrongReleaseFn(), value);
}

llvm::Value *IRGenFunction::emitLoadRefcountedPtr(Address addr,
                                                  ReferenceCounting style) {
  Address src = Builder.CreateElementBitCast(addr, IGM.getReferenceType(style));
  return Builder.CreateLoad(src);
}

llvm::Value *IRGenFunction::
emitIsUniqueCall(llvm::Value *value, ReferenceCounting style, SourceLoc loc, bool isNonNull) {
  FunctionPointer fn;
  bool nonObjC = !IGM.getAvailabilityRange().isContainedIn(
      IGM.Context.getObjCIsUniquelyReferencedAvailability());
  switch (style) {
  case ReferenceCounting::Native: {
    if (isNonNull)
      fn = IGM.getIsUniquelyReferenced_nonNull_nativeFunctionPointer();
    else
      fn = IGM.getIsUniquelyReferenced_nativeFunctionPointer();
  }
  break;
  case ReferenceCounting::Bridge: {
    if (!isNonNull)
      unimplemented(loc, "optional bridge ref");

    if (nonObjC)
      fn =
          IGM.getIsUniquelyReferencedNonObjC_nonNull_bridgeObjectFunctionPointer();
    else
      fn = IGM.getIsUniquelyReferenced_nonNull_bridgeObjectFunctionPointer();
  }
  break;
  case ReferenceCounting::ObjC:
  case ReferenceCounting::Unknown: {
    if (nonObjC) {
      if (isNonNull)
        fn = IGM.getIsUniquelyReferencedNonObjC_nonNullFunctionPointer();
      else
        fn = IGM.getIsUniquelyReferencedNonObjCFunctionPointer();
    } else {
      if (isNonNull)
        fn = IGM.getIsUniquelyReferenced_nonNullFunctionPointer();
      else
        fn = IGM.getIsUniquelyReferencedFunctionPointer();
    }
  }
  break;
  case ReferenceCounting::Error:
  case ReferenceCounting::Block:
  case ReferenceCounting::Custom:
  case ReferenceCounting::None:
    llvm_unreachable("Unexpected LLVM type for a refcounted pointer.");
  }

  llvm::CallInst *call = Builder.CreateCall(fn, value);
  call->setDoesNotThrow();
  return call;
}

llvm::Value *IRGenFunction::emitIsEscapingClosureCall(
    llvm::Value *value, SourceLoc sourceLoc, unsigned verificationType) {
  auto loc = SILLocation::decode(sourceLoc, IGM.Context.SourceMgr);
  auto line = llvm::ConstantInt::get(IGM.Int32Ty, loc.line);
  auto col = llvm::ConstantInt::get(IGM.Int32Ty, loc.column);

  // Only output the filepath in debug mode. It is going to leak into the
  // executable. This is the same behavior as asserts.
  bool shouldOptimize = IGM.IRGen.Opts.shouldOptimize();
  auto filename = shouldOptimize
                      ? IGM.getAddrOfGlobalString("")
                      : IGM.getAddrOfGlobalString(loc.filename);
  auto filenameLength = llvm::ConstantInt::get(
      IGM.Int32Ty, shouldOptimize ? 0 : loc.filename.size());
  auto type = llvm::ConstantInt::get(IGM.Int32Ty, verificationType);
  llvm::CallInst *call = Builder.CreateCall(
      IGM.getIsEscapingClosureAtFileLocationFunctionPointer(),
      {value, filename, filenameLength, line, col, type});
  call->setDoesNotThrow();
  return call;
}

namespace {
/// Basic layout and common operations for box types.
class BoxTypeInfo : public HeapTypeInfo<BoxTypeInfo> {
  bool IsNonTransferable;

public:
  BoxTypeInfo(IRGenModule &IGM, bool isNonTransferable)
      : HeapTypeInfo(ReferenceCounting::Native, IGM.RefCountedPtrTy,
                     IGM.getPointerSize(), IGM.getHeapObjectSpareBits(),
                     IGM.getPointerAlignment()),
        IsNonTransferable(isNonTransferable) {}

  ReferenceCounting getReferenceCounting() const {
    // Boxes are always native-refcounted.
    return ReferenceCounting::Native;
  }

  /// Contents that use non-atomic reference counting aren't 'Transferable',
  /// so a box of them can't be referenced by a 'Transferable' value either.
  bool isNonTransferable() const { return IsNonTransferable; }

  /// Allocate a box of the given type.
  virtual OwnedAddress
  allocate(IRGenFunction &IGF, GenericEnvironment *env, SILBoxType *box,
           const llvm::Twine &name) const = 0;

  /// Deallocate an uninitialized box.
  virtual void
  deallocate(IRGenFunction &IGF, llvm::Value *box, SILType boxedType) const = 0;

  /// Project the address of the contained value from a box.
  virtual Address
  project(IRGenFunction &IGF, llvm::Value *box, SILType boxedType) const = 0;
};

/// Common implementation for empty box type info.
class EmptyBoxTypeInfo final : public BoxTypeInfo {
public:
  void printForAbstractTypeLayoutInfo(
      IRGenModule &IGM, llvm::raw_ostream &OS,
      unsigned indentation) const override {
    printForAbstractTypeLayoutInfoBase(IGM, OS, indentation, this);
  }

  std::unique_ptr<SerializableHiddenTypeInfoRepresentation>
  createSerializableHiddenTypeInfoRepresentation(
      IRGenModule &) const override {
    unsupportedSerializableHiddenTypeInfoRepresentation();
  }

  EmptyBoxTypeInfo(IRGenModule &IGM)
      : BoxTypeInfo(IGM, /*isNonTransferable=*/false) {}

  OwnedAddress
  allocate(IRGenFunction &IGF, GenericEnvironment *env, SILBoxType *box,
           const llvm::Twine &name) const override {
    auto boxedType = getSILBoxFieldType(
          IGF.IGM.getMaximalTypeExpansionContext(),
          box, IGF.IGM.getSILModule().Types, 0);
    return OwnedAddress(IGF.getTypeInfo(boxedType).getUndefAddress(),
                        IGF.emitAllocEmptyBoxCall());
  }

  void
  deallocate(IRGenFunction &IGF, llvm::Value *box, SILType boxedType)
  const override {
    /* Nothing to do; the box should be nil. */
  }

  Address
  project(IRGenFunction &IGF, llvm::Value *box, SILType boxedType)
  const override {
    return IGF.getTypeInfo(boxedType).getUndefAddress();
  }
};

/// Common implementation for non-fixed box type info.
class NonFixedBoxTypeInfo final : public BoxTypeInfo {
public:
  void printForAbstractTypeLayoutInfo(
      IRGenModule &IGM, llvm::raw_ostream &OS,
      unsigned indentation) const override {
    printForAbstractTypeLayoutInfoBase(IGM, OS, indentation, this);
  }

  std::unique_ptr<SerializableHiddenTypeInfoRepresentation>
  createSerializableHiddenTypeInfoRepresentation(
      IRGenModule &) const override {
    unsupportedSerializableHiddenTypeInfoRepresentation();
  }

  NonFixedBoxTypeInfo(IRGenModule &IGM, bool isNonTransferable)
      : BoxTypeInfo(IGM, isNonTransferable) {}

  OwnedAddress
  allocate(IRGenFunction &IGF, GenericEnvironment *env, SILBoxType *boxType,
           const llvm::Twine &name) const override {
    auto boxedType = getSILBoxFieldType(
          IGF.IGM.getMaximalTypeExpansionContext(),
          boxType, IGF.IGM.getSILModule().Types, 0);
    auto &ti = IGF.getTypeInfo(boxedType);
    // Use the runtime to allocate a box of the appropriate size.
    auto metadata = IGF.emitTypeMetadataRefForLayout(boxedType);
    llvm::Value *box, *address;
    IGF.emitAllocBoxCall(metadata, /*mallocTypeId*/ std::nullopt, box,
                         address);
    address = IGF.Builder.CreateBitCast(address, IGF.IGM.PtrTy);
    return {ti.getAddressForPointer(address), box};
  }

  void
  deallocate(IRGenFunction &IGF, llvm::Value *box, SILType boxedType)
  const override {
    auto metadata = IGF.emitTypeMetadataRefForLayout(boxedType);
    IGF.emitDeallocBoxCall(box, metadata);
  }

  Address
  project(IRGenFunction &IGF, llvm::Value *box, SILType boxedType)
  const override {
    auto &ti = IGF.getTypeInfo(boxedType);
    auto metadata = IGF.emitTypeMetadataRefForLayout(boxedType);
    llvm::Value *address = IGF.emitProjectBoxCall(box, metadata);
    address = IGF.Builder.CreateBitCast(address, IGF.IGM.PtrTy);
    return ti.getAddressForPointer(address);
  }
};

/// Base implementation for fixed-sized boxes.
class FixedBoxTypeInfoBase : public BoxTypeInfo {
  HeapLayout layout;

public:
  FixedBoxTypeInfoBase(IRGenModule &IGM, HeapLayout &&layout,
                       bool isNonTransferable)
      : BoxTypeInfo(IGM, isNonTransferable), layout(std::move(layout)) {
    // Trivial empty layouts should always use EmptyBoxTypeInfo instead
    assert(!layout.isKnownEmpty()
           || !layout.isTriviallyDestroyable());
  }

  OwnedAddress
  allocate(IRGenFunction &IGF, GenericEnvironment *env, SILBoxType *box,
           const llvm::Twine &name)
  const override {
    auto boxedType = getSILBoxFieldType(
          IGF.IGM.getMaximalTypeExpansionContext(),
          box, IGF.IGM.getSILModule().Types, 0);
    // Allocate a new object using the layout.
    auto boxedInterfaceType = boxedType;
    if (env) {
      boxedInterfaceType = boxedType.mapTypeOutOfEnvironment();
    }

    auto boxDescriptor = IGF.IGM.getAddrOfBoxDescriptor(
        boxedInterfaceType,
        env ? env->getGenericSignature().getCanonicalSignature()
            : CanGenericSignature());
    llvm::Value *allocation = IGF.emitUnmanagedAlloc(layout, name,
                                                     boxDescriptor);
    // Store metadata for the necessary bindings if present.
    if (layout.hasBindings()) {
      auto allocationAddr = layout.emitCastTo(IGF, allocation);
      auto bindingsAddr = layout.getElement(layout.getBindingsIndex())
        .project(IGF, allocationAddr, nullptr);
      layout.getBindings().save(IGF, bindingsAddr, box->getSubstitutions());
    }

    Address rawAddr = project(IGF, allocation, boxedType);
    return {rawAddr, allocation};
  }

  void
  deallocate(IRGenFunction &IGF, llvm::Value *box, SILType _)
  const override {
    auto size = layout.emitSize(IGF.IGM);
    auto alignMask = layout.emitAlignMask(IGF.IGM);
    auto maybeDescriptor = layout.computeTypedMallocTypeDescriptor(IGF.IGM);
    emitDeallocateUninitializedHeapObject(IGF, box, size, alignMask,
                                          maybeDescriptor);
  }

  Address
  project(IRGenFunction &IGF, llvm::Value *box, SILType boxedType)
  const override {
    Address rawAddr = layout.emitCastTo(IGF, box);
    rawAddr = layout.getElement(0).project(IGF, rawAddr, std::nullopt);
    auto &ti = IGF.getTypeInfo(boxedType);
    return IGF.Builder.CreateElementBitCast(rawAddr, ti.getStorageType());
  }
};

static HeapLayout getHeapLayoutForSingleTypeInfo(IRGenModule &IGM,
                                                 const TypeInfo &ti) {
  return HeapLayout(IGM, LayoutStrategy::Optimal, SILType(), &ti);
}

/// Common implementation for POD boxes of a known stride and alignment.
class PODBoxTypeInfo final : public FixedBoxTypeInfoBase {
public:
  void printForAbstractTypeLayoutInfo(
      IRGenModule &IGM, llvm::raw_ostream &OS,
      unsigned indentation) const override {
    printForAbstractTypeLayoutInfoBase(IGM, OS, indentation, this);
  }

  std::unique_ptr<SerializableHiddenTypeInfoRepresentation>
  createSerializableHiddenTypeInfoRepresentation(
      IRGenModule &) const override {
    unsupportedSerializableHiddenTypeInfoRepresentation();
  }

  PODBoxTypeInfo(IRGenModule &IGM, Size stride, Alignment alignment)
      : FixedBoxTypeInfoBase(
            IGM,
            getHeapLayoutForSingleTypeInfo(
                IGM, IGM.getOpaqueStorageTypeInfo(stride, alignment)),
            /*isNonTransferable=*/false) {}
};

/// Common implementation for single-refcounted boxes.
class SingleRefcountedBoxTypeInfo final : public FixedBoxTypeInfoBase {
public:
  void printForAbstractTypeLayoutInfo(
      IRGenModule &IGM, llvm::raw_ostream &OS,
      unsigned indentation) const override {
    printForAbstractTypeLayoutInfoBase(IGM, OS, indentation, this);
  }

  std::unique_ptr<SerializableHiddenTypeInfoRepresentation>
  createSerializableHiddenTypeInfoRepresentation(
      IRGenModule &) const override {
    unsupportedSerializableHiddenTypeInfoRepresentation();
  }

  SingleRefcountedBoxTypeInfo(IRGenModule &IGM, ReferenceCounting refcounting,
                              bool isNonTransferable)
      : FixedBoxTypeInfoBase(
            IGM,
            getHeapLayoutForSingleTypeInfo(
                IGM, isNonTransferable
                         ? IGM.getNonTransferableNativeObjectTypeInfo()
                         : IGM.getReferenceObjectTypeInfo(refcounting)),
            isNonTransferable) {
    ASSERT(!isNonTransferable || refcounting == ReferenceCounting::Native);
  }
};

/// Implementation of a box for a specific type.
class FixedBoxTypeInfo final : public FixedBoxTypeInfoBase {
  static SILType getFieldType(IRGenModule &IGM, SILBoxType *T) {
    return getSILBoxFieldType(IGM.getMaximalTypeExpansionContext(),
                              T, IGM.getSILModule().Types, 0);
  }
  
  static HeapLayout getHeapLayout(IRGenModule &IGM, SILBoxType *T) {
    SmallVector<SILType> fieldTypes;
    fieldTypes.push_back(getFieldType(IGM, T));
    
    auto bindings = NecessaryBindings::forFixedBox(IGM, T);
    unsigned bindingsIndex = 0;
    SmallVector<const TypeInfo *, 4> fields;
    fields.push_back(&IGM.getTypeInfo(fieldTypes[0]));
    
    if (!bindings.empty()) {
      bindingsIndex = 1;
      auto bindingsSize = bindings.getBufferSize(IGM);
      auto &bindingsTI = IGM.getOpaqueStorageTypeInfo(bindingsSize,
                                                    IGM.getPointerAlignment());
      fieldTypes.push_back(SILType());
      fields.push_back(&bindingsTI);
    }
    
    return HeapLayout(IGM, LayoutStrategy::Optimal,
                      fieldTypes, fields,
                      /* type to fill */ nullptr,
                      std::move(bindings), bindingsIndex);
  }

public:
  void printForAbstractTypeLayoutInfo(
      IRGenModule &IGM, llvm::raw_ostream &OS,
      unsigned indentation) const override {
    printForAbstractTypeLayoutInfoBase(IGM, OS, indentation, this);
  }

  std::unique_ptr<SerializableHiddenTypeInfoRepresentation>
  createSerializableHiddenTypeInfoRepresentation(
      IRGenModule &) const override {
    unsupportedSerializableHiddenTypeInfoRepresentation();
  }

  FixedBoxTypeInfo(IRGenModule &IGM, SILBoxType *T)
      : FixedBoxTypeInfoBase(IGM, getHeapLayout(IGM, T),
                             IGM.getTypeInfo(getFieldType(IGM, T))
                                 .usesNonAtomicReferenceCounting()) {}
};

} // end anonymous namespace

NecessaryBindings
NecessaryBindings::forFixedBox(IRGenModule &IGM, SILBoxType *box) {
  // Don't need to bind metadata if the type is concrete.
  if (!box->hasArchetype() && !box->hasTypeParameter()) {
    return {};
  }

  auto fieldTy = getSILBoxFieldType(IGM.getMaximalTypeExpansionContext(),
                                    box, IGM.getSILModule().Types, 0);
  auto fieldTI = cast<FixedTypeInfo>(&IGM.getTypeInfo(fieldTy));

  // If the type is trivially destroyable, or it's fixed-layout and copyable,
  // then we can always destroy it without binding type metadata.
  if (fieldTI->isTriviallyDestroyable(ResilienceExpansion::Maximal)
      || fieldTI->isCopyable(ResilienceExpansion::Maximal)) {
    return {};
  }

  NecessaryBindings bindings(box->getSubstitutions(),
                             /*no escape*/ false);

  // Collect bindings needed by a deinit-shaped function.
  auto deinitParam = SILParameterInfo(
    box->getLayout()->getFields()[0].getLoweredType(),
    ParameterConvention::Indirect_In);
  auto deinitFnTy = SILFunctionType::get(box->getLayout()->getGenericSignature(),
                                         SILExtInfo(),
                                         SILCoroutineKind::None,
                                         ParameterConvention::Direct_Guaranteed,
                                         deinitParam,
                                         {}, {}, std::nullopt,
                                         {}, {}, IGM.Context);
  bindings.computeBindings(IGM, deinitFnTy, /*consider param sources*/ false);
  return bindings;
}

const TypeInfo *TypeConverter::convertBoxType(SILBoxType *T) {
  // We can share a type info for all dynamic-sized heap metadata.
  // TODO: Multi-field boxes
  assert(T->getLayout()->getFields().size() == 1
         && "multi-field boxes not implemented yet");
  auto eltTy = getSILBoxFieldLoweredType(
    IGM.getMaximalTypeExpansionContext(), T, IGM.getSILModule().Types, 0);
  auto &eltTI = IGM.getTypeInfoForLowered(eltTy);
  bool isNonTransferable = eltTI.usesNonAtomicReferenceCounting();
  if (!eltTI.isFixedSize()) {
    auto *&boxTI =
        isNonTransferable ? NonTransferableNonFixedBoxTI : NonFixedBoxTI;
    if (!boxTI)
      boxTI = new NonFixedBoxTypeInfo(IGM, isNonTransferable);
    return boxTI;
  }

  // For fixed-sized types, we can emit concrete box metadata.
  auto &fixedTI = cast<FixedTypeInfo>(eltTI);

  // Because we assume in enums that payloads with a Builtin.NativeReference
  // which is also the type for indirect enum cases have extra inhabitants of
  // pointers we can't have a nil pointer as a representation for an empty box
  // type -- nil conflicts with the extra inhabitants. We return a static
  // singleton empty box object instead.
  //
  // (If the box needs no storage, but the type still carries a deinit,
  // then we still need to trigger that deinit when the box is freed.)
  if (fixedTI.isKnownEmpty(ResilienceExpansion::Maximal)
      && fixedTI.isTriviallyDestroyable(ResilienceExpansion::Maximal)) {
    if (!EmptyBoxTI)
      EmptyBoxTI = new EmptyBoxTypeInfo(IGM);
    return EmptyBoxTI;
  }

  // We can share box info for all similarly-shaped POD types.
  if (fixedTI.isTriviallyDestroyable(ResilienceExpansion::Maximal)
      && fixedTI.isCopyable(ResilienceExpansion::Maximal)) {
    auto stride = fixedTI.getFixedStride();
    auto align = fixedTI.getFixedAlignment();
    auto foundPOD = PODBoxTI.find({stride.getValue(),align.getValue()});
    if (foundPOD == PODBoxTI.end()) {
      auto newPOD = new PODBoxTypeInfo(IGM, stride, align);
      PODBoxTI.insert({{stride.getValue(), align.getValue()}, newPOD});
      return newPOD;
    }

    return foundPOD->second;
  }

  // We can share box info for all single-refcounted types.
  if (fixedTI.isSingleSwiftRetainablePointer(ResilienceExpansion::Maximal)) {
    auto *&boxTI = isNonTransferable
                       ? NonTransferableSwiftRetainablePointerBoxTI
                       : SwiftRetainablePointerBoxTI;
    if (!boxTI)
      boxTI = new SingleRefcountedBoxTypeInfo(IGM, ReferenceCounting::Native,
                                              isNonTransferable);
    return boxTI;
  }

  // TODO: Other common shapes? Optional-of-Refcounted would be nice.

  // Produce a tailored box metadata for the type.
  assert(T->getLayout()->getFields().size() == 1
         && "multi-field boxes not implemented yet");
  
  return new FixedBoxTypeInfo(IGM, T);
}

OwnedAddress
irgen::emitAllocateBox(IRGenFunction &IGF, CanSILBoxType boxType,
                       GenericEnvironment *env,
                       const llvm::Twine &name) {
  auto &boxTI = IGF.getTypeInfoForLowered(boxType).as<BoxTypeInfo>();
  assert(boxType->getLayout()->getFields().size() == 1
         && "multi-field boxes not implemented yet");
  return boxTI.allocate(IGF, env, boxType, name);
}

void irgen::emitDeallocateBox(IRGenFunction &IGF,
                              llvm::Value *box,
                              CanSILBoxType boxType) {
  auto &boxTI = IGF.getTypeInfoForLowered(boxType).as<BoxTypeInfo>();
  assert(boxType->getLayout()->getFields().size() == 1
         && "multi-field boxes not implemented yet");
  return boxTI.deallocate(
      IGF, box,
      getSILBoxFieldType(IGF.IGM.getMaximalTypeExpansionContext(), boxType,
                         IGF.IGM.getSILModule().Types, 0));
}

Address irgen::emitProjectBox(IRGenFunction &IGF,
                              llvm::Value *box,
                              CanSILBoxType boxType) {
  auto &boxTI = IGF.getTypeInfoForLowered(boxType).as<BoxTypeInfo>();
  assert(boxType->getLayout()->getFields().size() == 1
         && "multi-field boxes not implemented yet");
  return boxTI.project(
      IGF, box,
      getSILBoxFieldType(IGF.IGM.getMaximalTypeExpansionContext(), boxType,
                         IGF.IGM.getSILModule().Types, 0));
}

Address irgen::emitAllocateExistentialBoxInBuffer(
    IRGenFunction &IGF, SILType boxedType, Address destBuffer,
    GenericEnvironment *env, const llvm::Twine &name, bool isOutlined) {
  // Get a box for the boxed value.
  auto boxType = SILBoxType::get(boxedType.getASTType());
  auto &boxTI = IGF.getTypeInfoForLowered(boxType).as<BoxTypeInfo>();
  OwnedAddress owned = boxTI.allocate(IGF, env, boxType, name);
  Explosion box;
  box.add(owned.getOwner());
  boxTI.initialize(
      IGF, box,
      Address(IGF.Builder.CreateBitCast(destBuffer.getAddress(), IGF.IGM.PtrTy),
              owned.getOwner()->getType(), destBuffer.getAlignment()),
      isOutlined);
  return owned.getAddress();
}

#define DEFINE_VALUE_OP(ID)                                           \
void IRGenFunction::emit##ID(llvm::Value *value, Atomicity atomicity) { \
  if (doesNotRequireRefCounting(value)) return;                       \
  emitUnaryRefCountCall(*this, (atomicity == Atomicity::Atomic)       \
                        ? IGM.get##ID##Fn() : IGM.getNonAtomic##ID##Fn(), \
                        value);                                       \
}
#define DEFINE_ADDR_OP(ID)                                            \
void IRGenFunction::emit##ID(Address addr) {                          \
  emitUnaryRefCountCall(*this, IGM.get##ID##Fn(), addr.getAddress()); \
}
#define DEFINE_COPY_OP(ID)                                            \
void IRGenFunction::emit##ID(Address dest, Address src) {             \
  emitCopyLikeCall(*this, IGM.get##ID##Fn(), dest.getAddress(),       \
                   src.getAddress());                                 \
}
#define DEFINE_LOAD_WEAK_OP(ID)                                       \
llvm::Value *IRGenFunction::emit##ID(Address src, llvm::Type *type) { \
  return emitLoadWeakLikeCall(*this, IGM.get##ID##Fn(),               \
                              src.getAddress(), type);                \
}
#define DEFINE_STORE_WEAK_OP(ID)                                      \
void IRGenFunction::emit##ID(llvm::Value *value, Address src) {       \
  emitStoreWeakLikeCall(*this, IGM.get##ID##Fn(),                     \
                        src.getAddress(), value);                     \
}

#define NEVER_OR_SOMETIMES_LOADABLE_CHECKED_REF_STORAGE_HELPER(Name, Nativeness) \
  DEFINE_LOAD_WEAK_OP(Nativeness##Name##LoadStrong) \
  DEFINE_LOAD_WEAK_OP(Nativeness##Name##TakeStrong) \
  DEFINE_STORE_WEAK_OP(Nativeness##Name##Init) \
  DEFINE_STORE_WEAK_OP(Nativeness##Name##Assign) \
  DEFINE_ADDR_OP(Nativeness##Name##Destroy) \
  DEFINE_COPY_OP(Nativeness##Name##CopyInit) \
  DEFINE_COPY_OP(Nativeness##Name##CopyAssign) \
  DEFINE_COPY_OP(Nativeness##Name##TakeInit) \
  DEFINE_COPY_OP(Nativeness##Name##TakeAssign)
#define NEVER_LOADABLE_CHECKED_REF_STORAGE(Name, ...) \
  NEVER_OR_SOMETIMES_LOADABLE_CHECKED_REF_STORAGE_HELPER(Name, Unknown) \
  NEVER_OR_SOMETIMES_LOADABLE_CHECKED_REF_STORAGE_HELPER(Name, Native)
#define ALWAYS_LOADABLE_CHECKED_REF_STORAGE(Name, ...) \
  DEFINE_VALUE_OP(NativeStrongRetain##Name) \
  DEFINE_VALUE_OP(NativeStrongRetainAnd##Name##Release) \
  DEFINE_VALUE_OP(Native##Name##Release) \
  DEFINE_VALUE_OP(Native##Name##Retain)
#define SOMETIMES_LOADABLE_CHECKED_REF_STORAGE(Name, ...) \
  NEVER_OR_SOMETIMES_LOADABLE_CHECKED_REF_STORAGE_HELPER(Name, Unknown) \
  ALWAYS_LOADABLE_CHECKED_REF_STORAGE(Name, "...")
#include "swift/AST/ReferenceStorage.def"
#undef DEFINE_VALUE_OP
#undef DEFINE_ADDR_OP
#undef DEFINE_COPY_OP
#undef DEFINE_LOAD_WEAK_OP
#undef DEFINE_STORE_WEAK_OP
#undef NEVER_OR_SOMETIMES_LOADABLE_CHECKED_REF_STORAGE_HELPER

llvm::Value *IRGenFunction::getDynamicSelfMetadata() {
  assert(SelfValue && "no local self metadata");

  // If we already have a metatype, just return it.
  if (SelfKind == SwiftMetatype)
    return SelfValue;

  // We need to materialize a metatype. Emit the code for that once at the
  // top of the function and cache the result.

  // This is a slight optimization in the case of repeated access, but also
  // needed for correctness; when an @objc convenience initializer replaces
  // the 'self' value, we don't keep track of what the new 'self' value is
  // in IRGen, so we can't just grab the first function argument and assume
  // it's a valid 'self' at the point where DynamicSelfType metadata is needed.

  // Note that if DynamicSelfType was modeled properly as an opened archetype,
  // none of this would be an issue since it would be always be associated
  // with the correct value.

  llvm::IRBuilderBase::InsertPointGuard guard(Builder);
  auto insertPt = isa<llvm::Instruction>(SelfValue)
                      ? std::next(llvm::BasicBlock::iterator(
                            cast<llvm::Instruction>(SelfValue)))
                      : CurFn->getEntryBlock().begin();
  Builder.SetInsertPoint(insertPt);
  // Do not inherit the debug location of this insertion point, it could be
  // anything (e.g. the location of a dbg.declare).
  Builder.SetCurrentDebugLocation(llvm::DebugLoc());

  switch (SelfKind) {
  case SwiftMetatype:
    llvm_unreachable("Already handled");
  case ObjCMetatype:
    SelfValue = emitObjCMetadataRefForMetadata(*this, SelfValue);
    SelfKind = SwiftMetatype;
    break;
  case ObjectReference:
    SelfValue = emitDynamicTypeOfHeapObject(*this, SelfValue,
                                MetatypeRepresentation::Thick,
                                SILType::getPrimitiveObjectType(SelfType),
                                /*allow artificial*/ false);
    SelfKind = SwiftMetatype;
    break;
  }

  return SelfValue;
}

/// Given a non-tagged object pointer, load a pointer to its class object.
llvm::Value *irgen::emitLoadOfObjCHeapMetadataRef(IRGenFunction &IGF,
                                                  llvm::Value *object) {
  if (IGF.IGM.TargetInfo.hasISAMasking()) {
    object = IGF.Builder.CreateBitCast(object, IGF.IGM.PtrTy);
    llvm::Value *metadata = IGF.Builder.CreateLoad(
        Address(object, IGF.IGM.IntPtrTy, IGF.IGM.getPointerAlignment()));
    llvm::Value *mask = IGF.Builder.CreateLoad(IGF.IGM.getAddrOfObjCISAMask());
    metadata = IGF.Builder.CreateAnd(metadata, mask);
    metadata = IGF.Builder.CreateIntToPtr(metadata, IGF.IGM.TypeMetadataPtrTy);
    return metadata;
  } else if (IGF.IGM.TargetInfo.hasOpaqueISAs()) {
    return emitHeapMetadataRefForUnknownHeapObject(IGF, object);
  } else {
    object = IGF.Builder.CreateBitCast(object, IGF.IGM.PtrTy);
    llvm::Value *metadata = IGF.Builder.CreateLoad(Address(
        object, IGF.IGM.TypeMetadataPtrTy, IGF.IGM.getPointerAlignment()));
    return metadata;
  }
}

/// Given a pointer to a heap object (i.e. definitely not a tagged
/// pointer), load its heap metadata pointer.
static llvm::Value *emitLoadOfHeapMetadataRef(IRGenFunction &IGF,
                                              llvm::Value *object,
                                              IsaEncoding isaEncoding,
                                              bool suppressCast) {
  switch (isaEncoding) {
  case IsaEncoding::Pointer: {
    llvm::Value *slot =
        IGF.Builder.CreateBitCast(object, IGF.IGM.TypeMetadataPtrPtrTy);
    auto metadata = IGF.Builder.CreateLoad(Address(
        slot, IGF.IGM.TypeMetadataPtrTy, IGF.IGM.getPointerAlignment()));
    if (IGF.IGM.EnableValueNames && object->hasName())
      metadata->setName(llvm::Twine(object->getName()) + ".metadata");
    return metadata;
  }
      
  case IsaEncoding::ObjC: {
    // Feed the object pointer to object_getClass.
    llvm::Value *objcClass = emitLoadOfObjCHeapMetadataRef(IGF, object);
    objcClass = IGF.Builder.CreateBitCast(objcClass, IGF.IGM.TypeMetadataPtrTy);
    return objcClass;
  }
  }

  llvm_unreachable("Not a valid IsaEncoding.");
}

/// Given an object of class type, produce the heap metadata reference
/// as an %objc_class*.
llvm::Value *irgen::emitHeapMetadataRefForHeapObject(IRGenFunction &IGF,
                                                     llvm::Value *object,
                                                     CanType objectType,
                                                     bool suppressCast) {
  ClassDecl *theClass = objectType.getClassDecl();
  if ((theClass && isKnownNotTaggedPointer(IGF.IGM, theClass)) ||
      !IGF.IGM.ObjCInterop) {
    auto isaEncoding = getIsaEncodingForType(IGF.IGM, objectType);
    return emitLoadOfHeapMetadataRef(IGF, object, isaEncoding, suppressCast);
  }

  // OK, ask the runtime for the class pointer of this potentially-ObjC object.
  return emitHeapMetadataRefForUnknownHeapObject(IGF, object);
}

llvm::Value *irgen::emitHeapMetadataRefForHeapObject(IRGenFunction &IGF,
                                                     llvm::Value *object,
                                                     SILType objectType,
                                                     bool suppressCast) {
  return emitHeapMetadataRefForHeapObject(IGF, object,
                                          objectType.getASTType(),
                                          suppressCast);
}

/// Given an opaque class instance pointer, produce the type metadata reference
/// as a %type*.
///
/// You should only use this if you have an untyped object pointer with absolutely no type information.
/// Generally, it's better to use \c emitDynamicTypeOfHeapObject, which will
/// use the most efficient possible access pattern to get the dynamic type based on
/// the static type information.
static llvm::Value *emitDynamicTypeOfOpaqueHeapObject(IRGenFunction &IGF,
                                                  llvm::Value *object,
                                                  MetatypeRepresentation repr) {
  if (!IGF.IGM.ObjCInterop) {
    // Without objc interop, getting the dynamic type of an object is always
    // just a load of the isa pointer.

    assert(repr == MetatypeRepresentation::Thick
           && "objc metatypes should not occur without objc interop, "
              "and thin metadata should not be requested here");
    return emitLoadOfHeapMetadataRef(IGF, object, IsaEncoding::Pointer,
                                     /*suppressCast*/ false);
  }
  
  object = IGF.Builder.CreateBitCast(object, IGF.IGM.ObjCPtrTy);
  llvm::CallInst *metadata;
  
  switch (repr) {
  case MetatypeRepresentation::ObjC:
    metadata = IGF.Builder.CreateCall(
        IGF.IGM.getGetObjCClassFromObjectFunctionPointer(), object);
    metadata->setName(object->getName() + ".Type");
    break;
  case MetatypeRepresentation::Thick:
    metadata = IGF.Builder.CreateCall(IGF.IGM.getGetObjectTypeFunctionPointer(),
                                      object);
    metadata->setName(object->getName() + ".Type");
    break;
  case MetatypeRepresentation::Thin:
    llvm_unreachable("class metadata can't be thin");
  }
  
  metadata->setDoesNotThrow();
  metadata->setOnlyReadsMemory();
  return metadata;
}

llvm::Value *irgen::
emitHeapMetadataRefForUnknownHeapObject(IRGenFunction &IGF,
                                        llvm::Value *object) {
  object = IGF.Builder.CreateBitCast(object, IGF.IGM.ObjCPtrTy);
  auto metadata = IGF.Builder.CreateCall(
      IGF.IGM.getGetObjectClassFunctionPointer(), object);
  metadata->setName(object->getName() + ".Type");
  metadata->setCallingConv(IGF.IGM.getOptions().PlatformCCallingConvention);
  metadata->setDoesNotThrow();
  metadata->setOnlyReadsMemory();
  return metadata;
}

/// Given an object of class type, produce the type metadata reference
/// as a %type*.
llvm::Value *irgen::emitDynamicTypeOfHeapObject(IRGenFunction &IGF,
                                                llvm::Value *object,
                                                MetatypeRepresentation repr,
                                                SILType objectType,
                                                bool allowArtificialSubclasses){
  // C++ foreign reference types are imported as classes, but their instances
  // are plain C++ objects with no isa header.
  if (auto theClass = objectType.getClassDecl()) {
    if (theClass->isForeignReferenceType()) {
      assert(repr == MetatypeRepresentation::Thick &&
             "foreign reference types have no ObjC class object");
      return IGF.emitTypeMetadataRef(objectType.getASTType());
    }
  }

  switch (auto isaEncoding =
            getIsaEncodingForType(IGF.IGM, objectType.getASTType())) {
  case IsaEncoding::Pointer:
    // Directly load the isa pointer from a pure Swift class.
    return emitLoadOfHeapMetadataRef(IGF, object, isaEncoding,
                                     /*suppressCast*/ false);
  case IsaEncoding::ObjC:
    // A class defined in Swift that inherits from an Objective-C class may
    // end up dynamically subclassed by ObjC runtime hackery. The artificial
    // subclass isn't a formal Swift type, so isn't appropriate as the result
    // of `type(of:)`, but is still a physical subtype of the real class object,
    // so can be used for some purposes like satisfying type parameters in
    // generic signatures.
    if (allowArtificialSubclasses
        && hasKnownSwiftMetadata(IGF.IGM, objectType.getASTType()))
      return emitLoadOfHeapMetadataRef(IGF, object, isaEncoding,
                                       /*suppressCast*/ false);
   
    // Ask the Swift runtime to find the dynamic type. This will look through
    // dynamic subclasses of Swift classes, and use the -class message for
    // ObjC classes.
    return emitDynamicTypeOfOpaqueHeapObject(IGF, object, repr);
  }
  llvm_unreachable("unhandled ISA encoding");
}

/// What isa encoding mechanism does a type have?
IsaEncoding irgen::getIsaEncodingForType(IRGenModule &IGM,
                                         CanType type) {
  if (!IGM.ObjCInterop) return IsaEncoding::Pointer;

  // This needs to be kept up-to-date with hasKnownSwiftMetadata.

  if (auto theClass = type->getClassDecl()) {
    // We can access the isas of pure Swift classes directly.
    if (!theClass->checkAncestry(AncestryFlags::ClangImported))
      return IsaEncoding::Pointer;
    // For ObjC or mixed classes, we need to use object_getClass.
    return IsaEncoding::ObjC;
  }
  
  // Existentials use the encoding of the enclosed dynamic type.
  if (type->isAnyExistentialType()) {
    return getIsaEncodingForType(
        IGM, ExistentialArchetypeType::getAny(type)->getCanonicalType());
  }

  if (auto archetype = dyn_cast<ArchetypeType>(type)) {
    // If we have a concrete superclass constraint, just recurse.
    if (auto superclass = archetype->getSuperclass()) {
      return getIsaEncodingForType(IGM, superclass->getCanonicalType());
    }

    // Otherwise, we must just have a class constraint.  Use the
    // conservative answer.
    return IsaEncoding::ObjC;
  }

  // Non-class heap objects should be pure Swift, so we can access their isas
  // directly.
  return IsaEncoding::Pointer;
}

namespace {
uint64_t getTypedMemoryDescriptorStableSipHash(StringRef Str) {
  static const uint8_t K[16] = {0xb5, 0xd4, 0xc9, 0xeb, 0x79, 0x10, 0x4a, 0x79,
                                0x6f, 0xec, 0x8b, 0x1b, 0x42, 0x87, 0x81, 0xd4};

  uint8_t RawHashBytes[8];
  getSipHash_2_4_64(arrayRefFromStringRef(Str), K, RawHashBytes);
  return llvm::support::endian::read64le(RawHashBytes);
}
} // namespace

std::optional<uint64_t> irgen::computeTypedMallocTypeDescriptor(
    IRGenModule &IGM, HeapHeaderKind header,
    llvm::SmallVectorImpl<SILType> &fieldTypes,
    TypedMemoryCallsiteFlags callsiteFlags,
    ArrayRef<SILType> tailElementTypes) {
  if (!IGM.isTypedAllocationAvailable()) {
    return std::nullopt;
  }

  llvm::SmallVector<SILType, 8> storageEntries;
  auto rawPointerType = SILType::getRawPointerType(IGM.Context);
  switch (header) {
  case HeapHeaderKind::None:
    break;
  case HeapHeaderKind::ObjC:
    storageEntries.push_back(rawPointerType);
    break;
  case HeapHeaderKind::Swift:
    storageEntries.push_back(rawPointerType);
    storageEntries.push_back(rawPointerType);
    break;
  }
  storageEntries.append(fieldTypes.begin(), fieldTypes.end());

  llvm::SmallVector<LayoutSemanticsSpan, 4> layoutProperties;
  uint64_t offset = 0;
  for (auto fieldType : storageEntries) {
    auto &fieldTI = IGM.getTypeInfo(fieldType);
    auto *fieldTLE =
        fieldTI.buildTypeLayoutEntry(IGM, fieldType, /*useStructLayouts*/ true);

    if (!fieldTLE->isFixedSize(IGM)) {
      return std::nullopt;
    }

    if (offset) {
      uint64_t alignmentMask = fieldTLE->fixedAlignment(IGM)->getMaskValue();
      uint64_t alignedOffset = offset + alignmentMask;
      alignedOffset &= ~alignmentMask;
      if (alignedOffset > offset) {
        layoutProperties.push_back({offset, alignedOffset - offset,
                                    TypedMemoryLayoutSemantics::GenericData});
        offset = alignedOffset;
      }
    }

    if (!fieldTLE->computeLayoutSemantics(IGM, /*currentOffset=*/offset,
                                          layoutProperties)) {
      return std::nullopt;
    }

    offset += fieldTLE->fixedSize(IGM)->getValue();
  }

  // The tail element types form a union: they all start at the same offset,
  // aligned for all of them.
  llvm::SmallVector<TypeLayoutEntry *, 4> tailElementTLEs;
  uint64_t unionAlignmentMask = 0, unionSize = 0;
  for (auto tailElementType : tailElementTypes) {
    auto &tailElementTI = IGM.getTypeInfo(tailElementType);
    auto *tailElementTLE =
        tailElementTI.buildTypeLayoutEntry(IGM, tailElementType,
                                           /*useStructLayouts*/ true);
    if (!tailElementTLE->isFixedSize(IGM)) {
      return std::nullopt;
    }
    tailElementTLEs.push_back(tailElementTLE);
    unionAlignmentMask =
        std::max(unionAlignmentMask,
                 tailElementTLE->fixedAlignment(IGM)->getMaskValue());
    unionSize = std::max(unionSize, tailElementTLE->fixedSize(IGM)->getValue());
  }
  uint64_t unionOffset = (offset + unionAlignmentMask) & ~unionAlignmentMask;
  if (unionOffset > offset) {
    layoutProperties.push_back({offset, unionOffset - offset,
                                TypedMemoryLayoutSemantics::GenericData});
  }
  for (auto *tailElementTLE : tailElementTLEs) {
    if (!tailElementTLE->computeLayoutSemantics(IGM, unionOffset,
                                                layoutProperties)) {
      return std::nullopt;
    }
  }
  offset = unionOffset + unionSize;

  llvm::stable_sort(layoutProperties,
                    [&](LayoutSemanticsSpan L, LayoutSemanticsSpan R) {
                      return L.Offset < R.Offset;
                    });

  TypedMemoryLayoutSemantics layoutSemantics = TypedMemoryLayoutSemantics::None;
  SmallVector<TypedMemoryLayoutSemantics> unfolded;
  unfolded.resize(offset, TypedMemoryLayoutSemantics::None);
  for (auto &cur : layoutProperties) {
    for (size_t I = cur.Offset; I < cur.Offset + cur.Width; I++) {
      unfolded[I] |= cur.Semantics;
      layoutSemantics |= cur.Semantics;
    }
  }

  SmallVector<LayoutSemanticsSpan> coalesced;
  coalesced.push_back({0, 0, unfolded.front()});
  for (size_t I = 0; I < unfolded.size(); I++) {
    LayoutSemanticsSpan &last = coalesced.back();
    if (unfolded[I] == last.Semantics) {
      last.Width += 1;
    } else {
      coalesced.push_back({I, 1, unfolded[I]});
    }
  }

  std::string layoutString;
  llvm::raw_string_ostream layoutStream(layoutString);

  for (auto &S : coalesced) {
    layoutStream << "[" << S.Offset << "," << S.Width << ":"
                 << static_cast<uint16_t>(S.Semantics) << "]";
  }

  uint64_t hash =
      getTypedMemoryDescriptorStableSipHash(layoutString) & 0xffffffff;

  uint64_t summary = 0; // Version 0
  summary |= uint64_t(callsiteFlags) << 6; // Callsite flags
  summary |= 2 << 10;   // Type kind: Swift
  summary |= ((uint64_t)layoutSemantics) << 16;

  return hash | (summary << 32);
}
