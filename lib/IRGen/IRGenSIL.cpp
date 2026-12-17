//===--- IRGenSIL.cpp - Swift Per-Function IR Generation ------------------===//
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
//  This file implements basic setup and teardown for the class which
//  performs IR generation for function bodies.
//
//===----------------------------------------------------------------------===//

#include "swift/AST/ASTContext.h"
#include "swift/AST/ClangModuleLoader.h"
#include "swift/AST/Decl.h"
#include "swift/AST/DiagnosticsIRGen.h"
#include "swift/AST/ExtInfo.h"
#include "swift/AST/GenericEnvironment.h"
#include "swift/AST/IRGenOptions.h"
#include "swift/AST/ParameterList.h"
#include "swift/AST/Pattern.h"
#include "swift/AST/SemanticAttrs.h"
#include "swift/AST/SubstitutionMap.h"
#include "swift/AST/Type.h"
#include "swift/AST/TypeExpansionContext.h"
#include "swift/AST/Types.h"
#include "swift/Basic/Assertions.h"
#include "swift/Basic/ExternalUnion.h"
#include "swift/Basic/Range.h"
#include "swift/ClangImporter/ClangImporter.h"
#include "swift/IRGen/GenericRequirement.h"
#include "swift/IRGen/Linking.h"
#include "swift/SIL/ApplySite.h"
#include "swift/SIL/BasicBlockDatastructures.h"
#include "swift/SIL/BasicBlockUtils.h"
#include "swift/SIL/Dominance.h"
#include "swift/SIL/MemAccessUtils.h"
#include "swift/SIL/NodeDatastructures.h"
#include "swift/SIL/PrettyStackTrace.h"
#include "swift/SIL/SILDebugScope.h"
#include "swift/SIL/SILDeclRef.h"
#include "swift/SIL/SILInstruction.h"
#include "swift/SIL/SILLinkage.h"
#include "swift/SIL/SILModule.h"
#include "swift/SIL/SILType.h"
#include "swift/SIL/SILValue.h"
#include "swift/SIL/SILVisitor.h"
#include "swift/SIL/SILWitnessVisitor.h"
#include "swift/SIL/TerminatorUtils.h"
#include "clang/AST/ASTContext.h"
#include "clang/AST/DeclCXX.h"
#include "clang/AST/DeclObjC.h"
#include "clang/Basic/CodeGenOptions.h"
#include "clang/Basic/TargetInfo.h"
#include "clang/CodeGen/CodeGenABITypes.h"
#include "llvm/ADT/MapVector.h"
#include "llvm/ADT/TinyPtrVector.h"
#include "llvm/Analysis/ValueTracking.h"
#include "llvm/IR/Constant.h"
#include "llvm/IR/Constants.h"
#include "llvm/IR/DIBuilder.h"
#include "llvm/IR/DebugInfo.h"
#include "llvm/IR/DebugInfoMetadata.h"
#include "llvm/IR/Function.h"
#include "llvm/IR/InlineAsm.h"
#include "llvm/IR/Instructions.h"
#include "llvm/IR/IntrinsicInst.h"
#include "llvm/IR/Intrinsics.h"
#include "llvm/IR/Module.h"
#include "llvm/Support/Debug.h"
#include "llvm/Support/ErrorHandling.h"
#include "llvm/Support/MathExtras.h"
#include "llvm/Transforms/Utils/Local.h"

#include <map>

#include "CallEmission.h"
#include "EntryPointArgumentEmission.h"
#include "Explosion.h"
#include "GenArchetype.h"
#include "GenBorrow.h"
#include "GenBuiltin.h"
#include "GenCall.h"
#include "GenCast.h"
#include "GenClass.h"
#include "GenConcurrency.h"
#include "GenConstant.h"
#include "GenDecl.h"
#include "GenEnum.h"
#include "GenExistential.h"
#include "GenFunc.h"
#include "GenHeap.h"
#include "GenIntegerLiteral.h"
#include "GenKeyPath.h"
#include "GenMeta.h"
#include "GenObjC.h"
#include "GenOpaque.h"
#include "GenPack.h"
#include "GenPointerAuth.h"
#include "GenPoly.h"
#include "GenProto.h"
#include "GenStruct.h"
#include "GenTuple.h"
#include "GenType.h"
#include "IRGenDebugInfo.h"
#include "IRGenModule.h"
#include "MetadataLayout.h"
#include "MetadataRequest.h"
#include "NativeConventionSchema.h"
#include "ReferenceTypeInfo.h"

#define DEBUG_TYPE "irgensil"

using namespace swift;
using namespace irgen;

namespace {

class LoweredValue;

struct DynamicallyEnforcedAddress {
  Address Addr;
  llvm::Value *ScratchBuffer;
};

struct CoroutineState {
  struct HeapAllocated {
    Address address;
  };
  struct CalleeAllocated {
    StackAddress address;
    llvm::Value *allocator;
  };
  using Implementation = TaggedUnion<HeapAllocated, CalleeAllocated>;
  Implementation Impl;
  llvm::Value *Continuation;
  TemporarySet Temporaries;
  bool isCalleeAllocated() const { return Impl.isa<CalleeAllocated>(); }
  StackAddress getCalleeAllocatedFrame() const {
    assert(isCalleeAllocated());
    return Impl.get<CalleeAllocated>().address;
  }
  Address getBuffer() const {
    if (isCalleeAllocated()) {
      return Impl.get<CalleeAllocated>().address.getAddress();
    }
    return Impl.get<HeapAllocated>().address;
  }
  llvm::Value *getAllocator() const {
    return Impl.get<CalleeAllocated>().allocator;
  }
};

/// Represents a SIL value lowered to IR, in one of these forms:
/// - an Address, corresponding to a SIL address value;
/// - an Explosion of (unmanaged) Values, corresponding to a SIL "register"; or
/// - a CallEmission for a partially-applied curried function or method.
class LoweredValue {
public:
  enum class Kind {
    /// The first three LoweredValue kinds correspond to a SIL address value.

    /// An address.
    Address,

    /// The address of a local state allocation, together with enough
    /// information to deallocate it.
    StackAddress,

    /// A @box together with the address of the box value.
    OwnedAddress,

    /// The lowered value of a begin_access instruction using dynamic
    /// enforcement.
    DynamicallyEnforcedAddress,

    /// A normal value, represented as an exploded array of llvm Values.
    ExplosionVector,

    /// The special case of a single explosion.
    SingletonExplosion,

    /// A value that represents a function pointer.
    FunctionPointer,

    /// A value that represents an Objective-C method that must be called with
    /// a form of objc_msgSend.
    ObjCMethod,

    /// The special case of an empty explosion.
    EmptyExplosion,

    /// A coroutine state.
    CoroutineState,
  };

  Kind kind;

private:
  using ExplosionVector = SmallVector<llvm::Value *, 4>;
  using SingletonExplosion = llvm::Value*;

  using Members = ExternalUnionMembers<Address,
                                       StackAddress,
                                       OwnedAddress,
                                       DynamicallyEnforcedAddress,
                                       ExplosionVector,
                                       SingletonExplosion,
                                       FunctionPointer,
                                       ObjCMethod,
                                       CoroutineState,
                                       void>;

  static Members::Index getMemberIndexForKind(Kind kind) {
    switch (kind) {
    case Kind::Address: return Members::indexOf<Address>();
    case Kind::StackAddress: return Members::indexOf<StackAddress>();
    case Kind::OwnedAddress: return Members::indexOf<OwnedAddress>();
    case Kind::DynamicallyEnforcedAddress: return Members::indexOf<DynamicallyEnforcedAddress>();
    case Kind::ExplosionVector: return Members::indexOf<ExplosionVector>();
    case Kind::SingletonExplosion: return Members::indexOf<SingletonExplosion>();
    case Kind::FunctionPointer: return Members::indexOf<FunctionPointer>();
    case Kind::ObjCMethod: return Members::indexOf<ObjCMethod>();
    case Kind::CoroutineState: return Members::indexOf<CoroutineState>();
    case Kind::EmptyExplosion: return Members::indexOf<void>();
    }
    llvm_unreachable("bad kind");
  }
  ExternalUnion<Kind, Members, getMemberIndexForKind> Storage;

  explicit LoweredValue(llvm::Value *singletonValue)
      : kind(Kind::SingletonExplosion) {
    Storage.emplace<SingletonExplosion>(kind, singletonValue);
  }

public:

  /// Create an address value without a stack restore point.
  LoweredValue(const Address &address)
      : kind(Kind::Address) {
    Storage.emplace<Address>(kind, address);
  }

  /// Create an address value with an optional stack restore point.
  LoweredValue(const StackAddress &address)
      : kind(Kind::StackAddress) {
    Storage.emplace<StackAddress>(kind, address);
  }

  /// Create an address value using dynamic enforcement.
  LoweredValue(const DynamicallyEnforcedAddress &address)
      : kind(Kind::DynamicallyEnforcedAddress) {
    Storage.emplace<DynamicallyEnforcedAddress>(kind, address);
  }

  LoweredValue(const FunctionPointer &fn)
      : kind(Kind::FunctionPointer) {
    Storage.emplace<FunctionPointer>(kind, fn);
  }

  LoweredValue(ObjCMethod &&objcMethod)
      : kind(Kind::ObjCMethod) {
    Storage.emplace<ObjCMethod>(kind, std::move(objcMethod));
  }

  LoweredValue(Explosion &e) {
    auto elts = e.claimAll();
    if (elts.empty()) {
      kind = Kind::EmptyExplosion;
    } else if (elts.size() == 1) {
      kind = Kind::SingletonExplosion;
      Storage.emplace<SingletonExplosion>(kind, elts.front());
    } else {
      kind = Kind::ExplosionVector;
      auto &explosion = Storage.emplace<ExplosionVector>(kind);
      explosion.append(elts.begin(), elts.end());
    }
  }

  LoweredValue(const OwnedAddress &boxWithAddress)
      : kind(Kind::OwnedAddress) {
    Storage.emplace<OwnedAddress>(kind, boxWithAddress);
  }

  LoweredValue(CoroutineState &&state)
      : kind(Kind::CoroutineState) {
    Storage.emplace<CoroutineState>(kind, std::move(state));
  }

  LoweredValue(LoweredValue &&lv)
      : kind(lv.kind) {
    Storage.moveConstruct(kind, std::move(lv.Storage));
  }

  static LoweredValue forSingletonExplosion(llvm::Value *value) {
    return LoweredValue(value);
  }

  LoweredValue &operator=(LoweredValue &&lv) {
    Storage.moveAssign(kind, lv.kind, std::move(lv.Storage));
    kind = lv.kind;
    return *this;
  }

  ~LoweredValue() {
    Storage.destruct(kind);
  }

  bool isAddress() const {
    return (kind == Kind::Address ||
            kind == Kind::StackAddress ||
            kind == Kind::DynamicallyEnforcedAddress);
  }
  bool isBoxWithAddress() const {
    return kind == Kind::OwnedAddress;
  }

  bool isExplosionVector() const { return kind == Kind::ExplosionVector; }

  const StackAddress &getStackAddress() const {
    return Storage.get<StackAddress>(kind);
  }

  const DynamicallyEnforcedAddress &getDynamicallyEnforcedAddress() const {
    return Storage.get<DynamicallyEnforcedAddress>(kind);
  }

  Address getAnyAddress() const {
    if (kind == LoweredValue::Kind::Address) {
      return Storage.get<Address>(kind);
    } else if (kind == LoweredValue::Kind::StackAddress) {
      return Storage.get<StackAddress>(kind).getAddress();
    } else {
      return getDynamicallyEnforcedAddress().Addr;
    }
  }

  Address getAddressOfBox() const {
    return Storage.get<OwnedAddress>(kind).getAddress();
  }

  ArrayRef<llvm::Value *> getKnownExplosionVector() const {
    return Storage.get<ExplosionVector>(kind);
  }

  llvm::Value *getKnownSingletonExplosion() const {
    return Storage.get<SingletonExplosion>(kind);
  }

  const FunctionPointer &getFunctionPointer() const {
    return Storage.get<FunctionPointer>(kind);
  }

  const ObjCMethod &getObjCMethod() const {
    return Storage.get<ObjCMethod>(kind);
  }

  const CoroutineState &getCoroutineState() const {
    return Storage.get<CoroutineState>(kind);
  }

  /// Produce an explosion for this lowered value.  Note that many
  /// different storage kinds can be turned into an explosion.
  Explosion getExplosion(IRGenFunction &IGF, SILType type) const {
    Explosion e;
    getExplosion(IGF, type, e);
    return e;
  }
  void getExplosion(IRGenFunction &IGF, SILType type, Explosion &ex) const;

  /// Produce an explosion which is known to be a single value.
  llvm::Value *getSingletonExplosion(IRGenFunction &IGF, SILType type) const;

  /// Produce a callee from this value.
  Callee getCallee(IRGenFunction &IGF, llvm::Value *selfValue,
                   CalleeInfo &&calleeInfo) const;
};

using PHINodeVector = llvm::TinyPtrVector<llvm::PHINode*>;

/// Represents a lowered SIL basic block. This keeps track
/// of SIL branch arguments so that they can be lowered to LLVM phi nodes.
struct LoweredBB {
  llvm::BasicBlock *bb;
  PHINodeVector phis;

  LoweredBB() = default;
  explicit LoweredBB(llvm::BasicBlock *bb, PHINodeVector &&phis)
    : bb(bb), phis(std::move(phis))
  {}
};

/// Visits a SIL Function and generates LLVM IR.
class IRGenSILFunction :
  public IRGenFunction, public SILInstructionVisitor<IRGenSILFunction>
{
public:
  llvm::DenseMap<SILValue, LoweredValue> LoweredValues;
  llvm::DenseMap<SILValue, StackAddress> LoweredPartialApplyAllocations;

  /// The storage of a split continuation, which the createSplitContinuation
  /// builtin allocates in this frame and the paired destroySplitContinuation
  /// builtin deallocates.
  llvm::DenseMap<SILValue, StackAddress> SplitContinuationAllocations;
  llvm::DenseMap<SILType, LoweredValue> LoweredUndefs;

  /// All alloc_ref instructions which allocate the object on the stack.
  llvm::SmallPtrSet<SILInstruction *, 8> StackAllocs;

  /// With closure captures it is actually possible to have two function
  /// arguments that both have the same name. Until this is fixed, we need to
  /// also hash the ArgNo here. Fragments of the same variable (e.g. the fields
  /// of an SROA'd tuple or struct) each need their own slot, so the encoded
  /// fragment path is part of the key as well.
  using StackSlotKey = std::tuple<unsigned, const SILDebugScope *, StringRef,
                                  llvm::SmallVector<uint64_t, 4>>;
  /// Keeps track of the mapping of source variables to -O0 shadow copy allocas.
  std::map<StackSlotKey, Address> ShadowStackSlots;
  llvm::SmallDenseMap<llvm::Value *, Address, 8> TaskAllocStackSlots;
  llvm::SmallDenseMap<Decl *, Identifier, 8> AnonymousVariables;
  llvm::SmallDenseSet<llvm::Value *, 4> PackShapeExpressions;
  /// To avoid inserting elements into ValueDomPoints twice.
  llvm::SmallDenseSet<llvm::Value *, 8> ValueVariables;
  /// Holds the DominancePoint of values that are storage for a source variable.
  SmallVector<std::pair<llvm::Value *, DominancePoint>, 8> ValueDomPoints;
  unsigned NumAnonVars = 0;

  /// Accumulative amount of allocated bytes on the stack. Used to limit the
  /// size for stack promoted objects.
  /// We calculate it on demand, so that we don't have to do it if the
  /// function does not have any stack promoted allocations.
  int EstimatedStackSize = -1;

  llvm::MapVector<SILBasicBlock *, LoweredBB> LoweredBBs;

  SILFunction *CurSILFn;
  // If valid, the address by means of which a return--which is direct in
  // SIL--is passed indirectly in IR.  Such indirection is necessary when the
  // value which would be returned directly cannot fit into registers.
  Address IndirectReturn;

  // A cached dominance analysis.
  std::unique_ptr<DominanceInfo> Dominance;

#ifndef NDEBUG
  /// For each instruction which might allocate pack metadata on stack, the
  /// corresponding cleanup instructions.
  ///
  /// Used to verify that every instruction on behalf of which on-stack pack
  /// metadata is emitted has some corresponding cleanup instructions.
  llvm::DenseMap<SILInstruction *, llvm::SmallVector<SILInstruction *, 2>>
      DynamicMetadataPackDeallocs;

  // A cached dead-end blocks analysis.
  std::unique_ptr<DeadEndBlocks> DeadEnds;
#endif
  /// For each instruction which did allocate pack metadata on-stack, the stack
  /// locations at which they were allocated.
  ///
  /// Used to emit cleanups for those allocations in
  /// emitDeallocateDynamicPackMetadataAllocas.
  llvm::DenseMap<SILInstruction *, llvm::SmallVector<StackPackAlloc, 2>>
      StackPackAllocs;

  IRGenSILFunction(IRGenModule &IGM, SILFunction *f, llvm::Function *llvmF);
  ~IRGenSILFunction();

  /// Generate IR for the SIL Function.
  void emitSILFunction();

  /// Calculates EstimatedStackSize.
  void estimateStackSize();

  inline bool isAddress(SILValue v) const {
    SILType type = v->getType();
    return type.isAddress() || type.getASTType() == IGM.Context.TheRawPointerType;
  }

  void setLoweredValue(SILValue v, LoweredValue &&lv) {
    auto inserted = LoweredValues.insert({v, std::move(lv)});
    assert(inserted.second && "already had lowered value for sil value?!");
    (void)inserted;
  }

  /// Create a new Address corresponding to the given SIL address value.
  void setLoweredAddress(SILValue v, const Address &address) {
    assert(isAddress(v) && "address for non-address value?!");
    setLoweredValue(v, address);
  }

  void setLoweredStackAddress(SILValue v, const StackAddress &address) {
    assert(isAddress(v) && "address for non-address value?!");
    setLoweredValue(v, address);
  }

  void setLoweredDynamicallyEnforcedAddress(SILValue v,
                                            const Address &address,
                                            llvm::Value *scratch) {
    assert(isAddress(v) && "address for non-address value?!");
    setLoweredValue(v, DynamicallyEnforcedAddress{address, scratch});
  }

  /// Create a new Explosion corresponding to the given SIL value.
  void setLoweredExplosion(SILValue v, Explosion &e) {
    assert(v->getType().isObject() && "explosion for address value?!");
    setLoweredValue(v, LoweredValue(e));
  }
  void setLoweredSingletonExplosion(SILValue v, llvm::Value *value) {
    assert(v->getType().isObject() && "explosion for address value?!");
    setLoweredValue(v, LoweredValue::forSingletonExplosion(value));
  }

  void setCorrespondingLoweredValues(SILInstructionResultArray results,
                                     Explosion &allValues) {
    for (SILValue result : results) {
      auto resultType = result->getType();
      auto &resultTI = getTypeInfo(resultType);

      // If the value is indirect, the next explosion value should just be
      // a pointer.
      if (resultType.isAddress()) {
        auto pointer = allValues.claimNext();
        setLoweredAddress(result, resultTI.getAddressForPointer(pointer));
        continue;
      }

      // Otherwise, claim out the right number of values.
      Explosion resultValue;
      cast<LoadableTypeInfo>(resultTI).reexplode(allValues, resultValue);
      setLoweredExplosion(result, resultValue);
    }
  }

  void setLoweredBox(SILValue v, const OwnedAddress &box) {
    assert(v->getType().isObject() && "box for address value?!");
    setLoweredValue(v, LoweredValue(box));
  }

  /// Map the given SIL value to a FunctionPointer value.
  void setLoweredFunctionPointer(SILValue v, const FunctionPointer &fnPtr) {
    assert(v->getType().isObject() && "function for address value?!");
    assert(v->getType().is<SILFunctionType>() &&
           "function for non-function value?!");
    setLoweredValue(v, fnPtr);
  }

  /// Create a new Objective-C method corresponding to the given SIL value.
  void setLoweredObjCMethod(SILValue v, SILDeclRef method) {
    assert(v->getType().isObject() && "function for address value?!");
    assert(v->getType().is<SILFunctionType>() &&
           "function for non-function value?!");
    setLoweredValue(v, ObjCMethod{method, SILType(), false});
  }

  /// Create a new Objective-C method corresponding to the given SIL value that
  /// starts its search from the given search type.
  ///
  /// Unlike \c setLoweredObjCMethod, which finds the method in the actual
  /// runtime type of the object, this routine starts at the static type of the
  /// object and searches up the class hierarchy (toward superclasses).
  ///
  /// \param searchType The class from which the Objective-C runtime will start
  /// its search for a method.
  ///
  /// \param startAtSuper Whether we want to start at the superclass of the
  /// static type (vs. the static type itself).
  void setLoweredObjCMethodBounded(SILValue v, SILDeclRef method,
                                   SILType searchType, bool startAtSuper) {
    assert(v->getType().isObject() && "function for address value?!");
    assert(v->getType().is<SILFunctionType>() &&
           "function for non-function value?!");
    setLoweredValue(v, ObjCMethod{method, searchType, startAtSuper});
  }

  void setLoweredCoroutine(SILValue tokenResult, CoroutineState &&state) {
    setLoweredValue(tokenResult, std::move(state));
  }

  LoweredValue &getUndefLoweredValue(SILType t, IRBuilder *b = nullptr) {
    auto found = LoweredUndefs.find(t);
    if (found != LoweredUndefs.end())
      return found->second;

    auto &ti = getTypeInfo(t);
    switch (t.getCategory()) {
    case SILValueCategory::Address: {
      Address undefAddr =
          ti.getAddressForPointer(llvm::UndefValue::get(IGM.PtrTy));
      LoweredUndefs.insert({t, LoweredValue(undefAddr)});
      break;
    }

    case SILValueCategory::Object: {
      auto schema = ti.getSchema();
      Explosion e;
      for (auto &elt : schema) {
        assert(!elt.isAggregate()
               && "non-scalar element in loadable type schema?!");
        llvm::Value *undef = llvm::UndefValue::get(elt.getScalarType());
        if (b) {
          undef = b->CreateFreeze(undef);
        }
        e.add(undef);
      }
      LoweredUndefs.insert({t, LoweredValue(e)});
      break;
    }
    }

    found = LoweredUndefs.find(t);
    assert(found != LoweredUndefs.end());
    return found->second;
  }

  /// Get the LoweredValue corresponding to the given SIL value, which must
  /// have been lowered.
  LoweredValue &getLoweredValue(SILValue v, IRBuilder *b = nullptr) {
    if (isa<SILUndef>(v))
      return getUndefLoweredValue(v->getType(), b);

    auto foundValue = LoweredValues.find(v);
    assert(foundValue != LoweredValues.end() &&
           "no lowered explosion for sil value!");
    return foundValue->second;
  }

  /// Get the Address of a SIL value of address type, which must have been
  /// lowered.
  Address getLoweredAddress(SILValue v, IRBuilder *b = nullptr) {
    return getLoweredValue(v, b).getAnyAddress();
  }

  StackAddress getLoweredStackAddress(SILValue v) {
    return getLoweredValue(v).getStackAddress();
  }

  llvm::Value *getLoweredDynamicEnforcementScratchBuffer(BeginAccessInst *v) {
    return getLoweredValue(v).getDynamicallyEnforcedAddress().ScratchBuffer;
  }

  const CoroutineState &getLoweredCoroutine(SILValue v) {
    return getLoweredValue(v).getCoroutineState();
  }

  /// Add the unmanaged LLVM values lowered from a SIL value to an explosion.
  void getLoweredExplosion(SILValue v, Explosion &e) {
    getLoweredValue(v).getExplosion(*this, v->getType(), e);
  }
  /// Create an Explosion containing the unmanaged LLVM values lowered from a
  /// SIL value.
  Explosion getLoweredExplosion(SILValue v, IRBuilder *b = nullptr) {
    return getLoweredValue(v, b).getExplosion(*this, v->getType());
  }

  /// Get the lowered value for the given value of optional type in a
  /// way that allows immediate peepholing.
  OptionalExplosion getLoweredOptionalExplosion(SILValue v) {
    assert(v->getType().getOptionalObjectType());

    if (auto enumInst = dyn_cast<EnumInst>(v)) {
      if (enumInst->hasOperand()) {
        assert(enumInst->getElement() == IGM.Context.getOptionalSomeDecl());
        return OptionalExplosion::forSome([&](Explosion &out) {
          getLoweredExplosion(enumInst->getOperand(), out);
        });
      } else {
        assert(enumInst->getElement() == IGM.Context.getOptionalNoneDecl());
        return OptionalExplosion::forNone();
      }
    }

    return OptionalExplosion::forOptional([&](Explosion &out) {
      getLoweredExplosion(v, out);
    });
  }

  /// Return the single member of the lowered explosion for the
  /// given SIL value.
  llvm::Value *getLoweredSingletonExplosion(SILValue v) {
    return getLoweredValue(v).getSingletonExplosion(*this, v->getType());
  }

  LoweredBB &getLoweredBB(SILBasicBlock *bb) {
    auto foundBB = LoweredBBs.find(bb);
    assert(foundBB != LoweredBBs.end() && "no llvm bb for sil bb?!");
    return foundBB->second;
  }

  TypeExpansionContext getExpansionContext() {
    return TypeExpansionContext(*CurSILFn);
  }

  SILType getLoweredTypeInContext(SILType ty) {
    return CurSILFn->getModule()
        .Types.getLoweredType(ty.getASTType(), getExpansionContext())
        .getCategoryType(ty.getCategory());
  }

  StringRef getOrCreateAnonymousVarName(VarDecl *Decl) {
    Identifier &Name = AnonymousVariables[Decl];
    if (Name.empty()) {
      {
        llvm::SmallString<64> NameBuffer;
        llvm::raw_svector_ostream S(NameBuffer);
        S << "$_" << NumAnonVars++;
        Name = IGM.Context.getIdentifier(NameBuffer);
      }
      AnonymousVariables.insert({Decl, Name});
    }
    return Name.str();
  }

  template <class DebugVarCarryingInst>
  StringRef getVarName(DebugVarCarryingInst *i, bool &IsAnonymous) {
    auto VarInfo = i->getVarInfo();
    if (!VarInfo)
      return StringRef();

    StringRef Name = VarInfo->Name;
    // The $match variables generated by the type checker are not
    // guaranteed to be unique within their scope, but they have
    // unique VarDecls.
    if ((Name.empty() || Name == "$match") && i->getDecl()) {
      IsAnonymous = true;
      return getOrCreateAnonymousVarName(i->getDecl());
    }
    return Name;
  }

#ifndef NDEBUG
  DeadEndBlocks *getDeadEndBlocks() {
    if (!DeadEnds) {
      DeadEnds.reset(new DeadEndBlocks(CurSILFn));
    }
    return DeadEnds.get();
  }
#endif

  /// To make it unambiguous whether a `var` binding has been initialized,
  /// zero-initialize the shadow copy alloca. LLDB uses the first pointer-sized
  /// field to recognize to detect uninitialized variables. This can be
  /// removed once swiftc switches to @llvm.dbg.addr() intrinsics.
  void zeroInit(llvm::AllocaInst *AI) {
    if (!AI)
      return;

    // Only do this at -Onone.
    auto optAllocationSize = AI->getAllocationSizeInBits(IGM.DataLayout);
    if (!optAllocationSize)
      return;
    uint64_t Size = *optAllocationSize / 8;
    if (IGM.IRGen.Opts.shouldOptimize() || !Size)
      return;

    llvm::IRBuilder<> ZeroInitBuilder(AI->getNextNode());
    ZeroInitBuilder.SetInsertPoint(getEarliestInsertionPoint()->getIterator());
    // No debug location is how LLVM marks prologue instructions.
    ZeroInitBuilder.SetCurrentDebugLocation(nullptr);
    // note that this memset is before lifetime.start which is Undefined
    // Behaviour in LLVM
    llvm::CallInst *Memset =
        ZeroInitBuilder.CreateMemSet(AI, llvm::ConstantInt::get(IGM.Int8Ty, 0),
                                     Size, llvm::MaybeAlign(AI->getAlign()));

    // memtag-stack tagging needs to use this metadata to determine whether to
    // delay tagging until after the memset. This can be removed if the memset
    // is removed or moved after the lifetime.start
    llvm::LLVMContext *Ctx = &Memset->getContext();
    llvm::MDNode *Meta =
        llvm::MDNode::get(*Ctx, llvm::MDString::get(*Ctx, "true"));
    Memset->setMetadata("Swift.isSwiftLLDBpreinit", Meta);
  }

  /// Try to emit an inline assembly gadget which extends the lifetime of
  /// \p Var. Returns whether or not this was successful.
  bool emitLifetimeExtendingUse(llvm::Value *Var) {
    llvm::Type *ArgTys;
    auto *Ty = Var->getType();
    // Vectors, Pointers and Floats are expected to fit into a register.
    if (Ty->isPointerTy() || Ty->isFloatingPointTy() || Ty->isVectorTy())
      ArgTys = {Ty};
    else {
      // If this is not a scalar or vector type, we can't handle it.
      if (isa<llvm::StructType>(Ty))
        return false;
      // The storage is guaranteed to be no larger than the register width.
      // Extend the storage so it would fit into a register.
      llvm::Type *IntTy;
      switch (IGM.getClangASTContext().getTargetInfo().getRegisterWidth()) {
      case 64:
        IntTy = IGM.Int64Ty;
        break;
      case 32:
        IntTy = IGM.Int32Ty;
        break;
      default:
        llvm_unreachable("unsupported register width");
      }
      ArgTys = {IntTy};
      Var = Var->getType()->getIntegerBitWidth() < IntTy->getIntegerBitWidth()
                ? Builder.CreateZExtOrBitCast(Var, IntTy)
                : Builder.CreateTruncOrBitCast(Var, IntTy);
    }
    // Emit an empty inline assembler expression depending on the register.
    auto *AsmFnTy = llvm::FunctionType::get(IGM.VoidTy, ArgTys, false);
    auto *InlineAsm = llvm::InlineAsm::get(AsmFnTy, "", "r", true);
    Builder.CreateAsmCall(InlineAsm, Var);
    return true;
  }

  /// At -Onone, forcibly keep all LLVM values that are tracked by
  /// debug variables alive by inserting an empty inline assembler
  /// expression depending on the value in the blocks dominated by the
  /// value.
  ///
  /// This is used only in async functions.
  void emitDebugVariableRangeExtension(const SILBasicBlock *CurBB) {
    if (IGM.IRGen.Opts.shouldOptimize())
      return;
    for (auto &Variable : ValueDomPoints) {
      llvm::Value *Var = Variable.first;
      DominancePoint VarDominancePoint = Variable.second;
      if (getActiveDominancePoint() == VarDominancePoint ||
          isActiveDominancePointDominatedBy(VarDominancePoint)) {
        bool ExtendedLifetime = emitLifetimeExtendingUse(Var);
        if (!ExtendedLifetime)
          continue;

        // Propagate dbg.values for Var into the current basic block. Note
        // that this shouldn't be necessary. LiveDebugValues should be doing
        // this but can't in general because it currently only tracks register
        // locations.
        llvm::BasicBlock *BB =
            isa<llvm::Instruction>(Var)
                ? cast<llvm::Instruction>(Var)->getParent()
                : &cast<llvm::Argument>(Var)->getParent()->getEntryBlock();
        llvm::BasicBlock *CurBB = Builder.GetInsertBlock();
        if (BB == CurBB)
          // The current basic block must be a successor of the dbg.value().
          continue;

        llvm::SmallVector<llvm::DbgVariableRecord *, 4> DbgValues;
        llvm::findDbgValues(Var, DbgValues);
        for (auto *DVR : DbgValues)
          if (DVR->getParent() == BB)
            IGM.DebugInfo->getBuilder().insertDbgValue(
                DVR->getValue(), DVR->getVariable(), DVR->getExpression(),
                DVR->getDebugLoc(), CurBB->getFirstInsertionPt());
      }
    }
  }

  /// Account for bugs in LLVM.
  ///
  /// - When a variable is spilled into a stack slot, LiveDebugValues fails to
  ///   recognize a restore of that slot for a different variable.
  ///
  /// - The LLVM type legalizer currently doesn't update debug
  ///   intrinsics when a large value is split up into smaller
  ///   pieces. Note that this heuristic as a bit too conservative
  ///   on 32-bit targets as it will also fire for doubles.
  ///
  /// - CodeGen Prepare may drop dbg.values pointing to PHI instruction.
  ///
  /// - A dbg_value of a global's address has no location at -O0; only
  ///   variables backed by a stack slot get one.
  bool needsShadowCopy(llvm::Value *Storage) {
    // If we have a constant data vector, we always need a shadow copy due to
    // bugs in LLVM.
    if (isa<llvm::ConstantDataVector>(Storage))
      return true;
    if (isa<llvm::GlobalValue>(Storage))
      return true;
    return !isa<llvm::Constant>(Storage);
  }

#ifndef NDEBUG
  /// Check if \p Val can be stored into \p Alloca, and emit some diagnostic
  /// info if it can't.
  bool canAllocaStoreValue(Address Alloca, llvm::Value *Val,
                           SILDebugVariable VarInfo) {
    bool canStore = Alloca.getElementType() == Val->getType();
    if (canStore)
      return true;
    llvm::errs() << "Invalid shadow copy:\n"
                 << "  Value : " << *Val << "\n"
                 << "  Alloca: " << *Alloca.getAddress() << "\n"
                 << "---\n"
                 << "Previous shadow copy into " << VarInfo.Name
                 << " in the same scope!\n"
                 << "Scope:\n";
    VarInfo.Scope->print(getSILModule());
    return false;
  }
#endif

  static bool isCallToSwiftTaskAlloc(llvm::Value *val) {
    auto *call = dyn_cast<llvm::CallInst>(val);
    if (!call)
      return false;
    auto *callee = call->getCalledFunction();
    if (!callee)
      return false;
    auto isTaskAlloc = callee->getName() == "swift_task_alloc";
    return isTaskAlloc;
  }

  static bool isCallToMalloc(llvm::Value *val) {
    auto *call = dyn_cast<llvm::CallInst>(val);
    if (!call)
      return false;
    auto *callee = call->getCalledFunction();
    return callee && callee->getName() == "malloc";
  }

  static bool isTaskAlloc(llvm::Value *Storage) {
    while (Storage) {
      if (auto *LdInst = dyn_cast<llvm::LoadInst>(Storage))
        Storage = LdInst->getOperand(0);
      else if (auto *GEPInst = dyn_cast<llvm::GetElementPtrInst>(Storage))
        Storage = GEPInst->getOperand(0);
      else if (auto *BCInst = dyn_cast<llvm::BitCastInst>(Storage))
        Storage = BCInst->getOperand(0);
      else if (auto *CallInst = dyn_cast<llvm::CallInst>(Storage))
        return isCallToSwiftTaskAlloc(CallInst);
      else
        break;
    }
    return false;
  }

  llvm::Value *emitTaskAllocShadowCopy(llvm::Value *Storage,
                                       const SILDebugScope *Scope,
                                       bool Init) {
    auto getRec = [&](llvm::Instruction *Orig) {
      llvm::Value *Inner =
        emitTaskAllocShadowCopy(Orig->getOperand(0), Scope, Init);
      if (!Init)
        return Inner;

      llvm::Instruction *Cloned = Orig->clone();
      Cloned->setOperand(0, Inner);
      Cloned->insertBefore(Orig->getIterator());
      return static_cast<llvm::Value *>(Cloned);
    };
    if (auto *LdInst = dyn_cast<llvm::LoadInst>(Storage))
      return getRec(LdInst);
    if (auto *GEPInst = dyn_cast<llvm::GetElementPtrInst>(Storage))
      return getRec(GEPInst);
    if (auto *BCInst = dyn_cast<llvm::BitCastInst>(Storage))
      return getRec(BCInst);
    if (auto *CallInst = dyn_cast<llvm::CallInst>(Storage)) {
      assert(isTaskAlloc(CallInst));
      auto Align = IGM.getPointerAlignment();
      auto &Alloca = TaskAllocStackSlots[CallInst];
      if (!Alloca.isValid())
        Alloca = createAlloca(Storage->getType(), Align, "taskalloc.debug");
      if (Init) {
        zeroInit(cast<llvm::AllocaInst>(Alloca.getAddress()));
        ArtificialLocation AutoRestore(Scope, IGM.DebugInfo.get(), Builder);
        auto *Store =
          Builder.CreateStore(Storage, Alloca.getAddress(), Align);
        Store->moveAfter(CallInst);
      }
      return Alloca.getAddress();
    }
    return Storage;
  }

  /// Unconditionally emit a stack shadow copy of an \c llvm::Value.
  Address emitShadowCopy(llvm::Value *Storage, SILDebugVariable VarInfo,
                         std::optional<Alignment> _Align, bool Init,
                         bool WasMoved) {
    auto Align = _Align.value_or(IGM.getPointerAlignment());
    auto &Alloca = ShadowStackSlots[getShadowStackSlotKey(VarInfo)];

    if (!Alloca.isValid())
      Alloca = createAlloca(Storage->getType(), Align, VarInfo.Name + ".debug");

    // If our value was ever moved, we may be reinitializing the shadow
    // copy. Insert the bit cast so that the types line up and we do not get the
    // duplicate shadow copy error (which triggers based off of type
    // differences).
    auto Address = Alloca;
    if (WasMoved) {
      auto nonPtrAllocaType = Alloca.getElementType();
      if (nonPtrAllocaType != Storage->getType())
        Address = Builder.CreateElementBitCast(Address, Storage->getType());
    }

    // This might happen because of non-loadable types.
    if (Storage->stripPointerCasts()->getType() == Alloca.getElementType())
      Storage = Storage->stripPointerCasts();

    assert(canAllocaStoreValue(Address, Storage, VarInfo) &&
           "bad scope?");

    if (Init) {
      // Zero init our bare allocation.
      zeroInit(cast<llvm::AllocaInst>(Alloca.getAddress()));
      ArtificialLocation AutoRestore(VarInfo.Scope, IGM.DebugInfo.get(),
                                     Builder);
      // But store into the address with maybe bitcast.
      Builder.CreateStore(Storage, Address.getAddress(), Align);
    }

    // If this allocation was moved at some point, we might be reinitializing a
    // shadow copy. In such a case, lets insert an identity bit cast so that our
    // callers will use this address with respect to the place where we
    // reinit. Otherwise, callers may use the alloca's insert point. The
    // optimizer will eliminate these later without issue.
    return Alloca;
  }

  /// Return the key of the shadow-copy slot for \p VarInfo.
  static StackSlotKey getShadowStackSlotKey(const SILDebugVariable &VarInfo) {
    llvm::SmallVector<uint64_t, 4> Fragment;
    // getFragmentPart() returns a temporary. Bind it to a local so the
    // elements we iterate over stay alive for the whole loop.
    SILDebugInfoExpression FragmentPart = VarInfo.DIExpr.getFragmentPart();
    for (const SILDIExprElement &Elt : FragmentPart.elements()) {
      Fragment.push_back(Elt.getKind());
      switch (Elt.getKind()) {
      case SILDIExprElement::OperatorKind:
        Fragment.push_back(uint64_t(Elt.getAsOperator()));
        break;
      case SILDIExprElement::DeclKind:
        Fragment.push_back(reinterpret_cast<uintptr_t>(Elt.getAsDecl()));
        break;
      case SILDIExprElement::ConstIntKind:
        Fragment.push_back(*Elt.getAsConstInt());
        break;
      case SILDIExprElement::TypeKind:
        Fragment.push_back(
            reinterpret_cast<uintptr_t>(Elt.getAsType().getPointer()));
        break;
      }
    }
    return {VarInfo.ArgNo, VarInfo.Scope, VarInfo.Name, std::move(Fragment)};
  }

  bool shouldShadowVariable(SILDebugVariable varInfo, bool isAnonymous) {
    return !IGM.IRGen.Opts.DisableDebuggerShadowCopies
      && !IGM.IRGen.Opts.shouldOptimize()
      // Shadow copies are only emitted at -Onone, but a deserialized function
      // might have been already optimized, so ignore those.
      && !CurSILFn->wasDeserializedCanonical()
      && (!CurSILFn->isSpecialization() ||
          !CurSILFn->getSpecializationInfo()->getParent()->wasDeserializedCanonical())
      && !isAnonymous;
  }

  bool shouldShadowStorage(llvm::Value *Storage,
                           llvm::Type *StorageType) {
    Storage = Storage->stripPointerCasts();
    if (isa<llvm::UndefValue>(Storage))
        return false;
    if (auto *Alloca = dyn_cast<llvm::AllocaInst>(Storage);
        Alloca && Alloca->isStaticAlloca() &&
        Alloca->getAllocatedType() == StorageType)
      return false;
    return needsShadowCopy(Storage);
  }

  /// At -Onone, emit a shadow copy of an Address in an alloca, so the
  /// register allocator doesn't elide the dbg.value intrinsic when
  /// register pressure is high.  There is a trade-off to this: With
  /// shadow copies, we lose the precise lifetime.
  llvm::Value *
  emitShadowCopyIfNeeded(llvm::Value *Storage, llvm::Type *StorageType,
                         SILDebugVariable VarInfo, bool IsAnonymous,
                         bool WasMoved,
                         SILDebugInfoExpression *ExprToExtend = nullptr,
                         std::optional<Alignment> Align = std::nullopt) {
    // Mark the shadow copy code as compiler-generated.
    ArtificialLocation AutoRestore(VarInfo.Scope, IGM.DebugInfo.get(), Builder);

    // Never emit shadow copies when optimizing, or if already on the stack.  No
    // debug info is emitted for refcounts either

    // Mark variables in async functions that don't generate a shadow copy for
    // lifetime extension, so they get spilled into the async context.
    if (!IGM.IRGen.Opts.shouldOptimize() &&
        (CurSILFn->isAsync() || CurSILFn->isCoroutine()))
      if (isa<llvm::AllocaInst>(Storage)) {
        if (emitLifetimeExtendingUse(Storage))
          if (ValueVariables.insert(Storage).second)
            ValueDomPoints.push_back({Storage, getActiveDominancePoint()});
      }

    if (!shouldShadowVariable(VarInfo, IsAnonymous)
        || !shouldShadowStorage(Storage, StorageType)) {
      return Storage;
    }

    // The same variable can be described in one scope by debug_values of
    // different storage kinds (e.g. a loadable value and, for async code, an
    // alloc_box projection). Shadow slots are keyed by {ArgNo, Scope, Name,
    // Fragment} and reuse one alloca, so a differently-typed store cannot fit
    // it; keep the existing shadow copy instead. rdar://181840734
    auto existingSlot =
        ShadowStackSlots.find(getShadowStackSlotKey(VarInfo));
    if (existingSlot != ShadowStackSlots.end() &&
        existingSlot->second.getElementType() != Storage->getType() &&
        existingSlot->second.getElementType() !=
            Storage->stripPointerCasts()->getType()) {
      return Storage;
    }

    // Emit a shadow copy.
    auto shadow = emitShadowCopy(Storage, VarInfo, Align, true, WasMoved)
                      .getAddress();

    // The shadow copy adds an extra layer of indirection.
    if (ExprToExtend)
      ExprToExtend->prependElements(
          {SILDIExprElement::createOperator(SILDIExprOperator::Dereference)});

    // Mark variables in async functions for lifetime extension, so they get
    // spilled into the async context.
    if (!IGM.IRGen.Opts.shouldOptimize() &&
        (CurSILFn->isAsync() || CurSILFn->isCoroutine())) {
      if (emitLifetimeExtendingUse(shadow)) {
        if (ValueVariables.insert(shadow).second)
          ValueDomPoints.push_back({shadow, getActiveDominancePoint()});
      }
    }

    return shadow;
  }

  /// Like \c emitShadowCopyIfNeeded() but takes an \c Address instead of an
  /// \c llvm::Value.
  llvm::Value *emitShadowCopyIfNeeded(Address Storage,
                                      llvm::Type *StorageType,
                                      SILDebugVariable VarInfo,
                                      bool IsAnonymous, bool WasMoved,
                                      SILDebugInfoExpression *ExprToExtend = nullptr) {
    return emitShadowCopyIfNeeded(Storage.getAddress(), StorageType,
                                  VarInfo, IsAnonymous, WasMoved,
                                  ExprToExtend, Storage.getAlignment());
  }

  /// Like \c emitShadowCopyIfNeeded() but takes an exploded value.
  void emitShadowCopyIfNeeded(SILValue &SILVal, SILDebugVariable VarInfo,
                              bool IsAnonymous, bool WasMoved,
                              llvm::SmallVectorImpl<llvm::Value *> &copy,
                              SILDebugInfoExpression *ExprToExtend = nullptr) {
    // Mark the shadow copy code as compiler-generated.
    ArtificialLocation AutoRestore(VarInfo.Scope, IGM.DebugInfo.get(), Builder);
    Explosion e = getLoweredExplosion(SILVal);

    // Only do this at -O0.
    if (!shouldShadowVariable(VarInfo, IsAnonymous)) {
      auto vals = e.claimAll();
      copy.append(vals.begin(), vals.end());

      // Mark variables in async functions for lifetime extension, so they get
      // spilled into the async context.
      if (!IGM.IRGen.Opts.shouldOptimize() &&
          (CurSILFn->isAsync() || CurSILFn->isCoroutine()))
        if (vals.begin() != vals.end()) {
          auto Value = vals.front();
          if (isa<llvm::Instruction>(Value) || isa<llvm::Argument>(Value))
            if (emitLifetimeExtendingUse(Value))
              if (ValueVariables.insert(Value).second)
                ValueDomPoints.push_back({Value, getActiveDominancePoint()});
        }
      return;
    }

    // Single or empty values.
    if (e.empty())
      return;

    if (e.size() == 1) {
      auto &ti = getTypeInfo(SILVal->getType());
      copy.push_back(emitShadowCopyIfNeeded(e.claimNext(), ti.getStorageType(),
                                            VarInfo, IsAnonymous, WasMoved,
                                            ExprToExtend));
      return;
    }

    auto &Alloca = ShadowStackSlots[getShadowStackSlotKey(VarInfo)];
    if (Alloca.isValid()) {
      (void)e.claimAll();
      // Async functions use the value of the artificial address.
      if (CurSILFn->isAsync()) {
        auto shadow = Alloca.getAddress();
        auto inst = cast<llvm::Instruction>(shadow);
        llvm::IRBuilder<> builder(inst->getNextNode());
        shadow =
            builder.CreateLoad(Alloca.getElementType(), Alloca.getAddress());
        copy.push_back(shadow);
        return;
      }
    } else {
      SILType Type = SILVal->getType();
      auto &LTI = cast<LoadableTypeInfo>(IGM.getTypeInfo(Type));
      Alloca =
        LTI.allocateStack(*this, Type, VarInfo.Name + ".debug").getAddress();
      zeroInit(cast<llvm::AllocaInst>(Alloca.getAddress()));
      LTI.initialize(*this, e, Alloca, false /* isOutlined */);
      auto shadow = Alloca.getAddress();
      // Async functions use the value of the artificial address.
      if (CurSILFn->isAsync() && emitLifetimeExtendingUse(shadow))
        if (ValueVariables.insert(shadow).second)
          ValueDomPoints.push_back({shadow, getActiveDominancePoint()});
    }
    copy.push_back(Alloca.getAddress());
  }

  void emitPackCountDebugVariable(llvm::Value *Shape) {
    if (!PackShapeExpressions.insert(Shape).second)
      return;
    llvm::SmallString<8> Buf;
    unsigned Position = PackShapeExpressions.size() - 1;
    llvm::raw_svector_ostream(Buf) << "$pack_count_" << Position;
    auto Name = IGM.Context.getIdentifier(Buf.str());
    SILDebugVariable Var(Name.str(), true, 0);
    Var.Scope = getDebugScope();
    Shape = emitShadowCopyIfNeeded(Shape, nullptr, Var, false,
                                   false /*was move*/);
    if (IGM.DebugInfo)
      IGM.DebugInfo->emitPackCountParameter(*this, Shape, Var);
  }

  /// Force all archetypes referenced by the type to be bound by this point.
  /// TODO: just make sure that we have a path to them that the debug info
  ///       can follow.
  void bindArchetypes(swift::Type Ty) {
    auto runtimeTy = IGM.getRuntimeReifiedType(Ty->getCanonicalType());
    if (!IGM.IRGen.Opts.shouldOptimize() && runtimeTy->hasArchetype())
      runtimeTy.visit([&](CanType t) {
        if (auto archetype = dyn_cast<ArchetypeType>(t)) {
          if (archetype->getValueType()) {
            emitValueGenericRef(archetype);
            return;
          }

          emitTypeMetadataRef(archetype);
        } else if (auto packType = dyn_cast<SILPackType>(t)) {
          llvm::Value *Shape = emitPackShapeExpression(t);
          emitPackCountDebugVariable(Shape);
        } else if (auto packType = dyn_cast<PackType>(t)) {
          llvm::Value *Shape = emitPackShapeExpression(t);
          emitPackCountDebugVariable(Shape);
        }
      });
  }

  /// Emit debug info for a function argument or a local variable.
  template <typename StorageType>
  void emitDebugVariableDeclaration(
      StorageType Storage, DebugTypeInfo Ty, SILType SILTy,
      SILDebugVariable VarInfo, bool InCoroContext = false,
      AddrDbgInstrKind DbgInstrKind = AddrDbgInstrKind::DbgDeclare) {
    assert(IGM.DebugInfo && "debug info not enabled");

    if (VarInfo.ArgNo) {
      PrologueLocation AutoRestore(IGM.DebugInfo.get(), Builder);
      IGM.DebugInfo->emitVariableDeclaration(
          Builder, Storage, Ty, VarInfo, InCoroContext,
          ArtificialKind::RealValue, DbgInstrKind);
      return;
    }

    IGM.DebugInfo->emitVariableDeclaration(
        Builder, Storage, Ty, VarInfo, InCoroContext,
        ArtificialKind::RealValue, DbgInstrKind);
  }

  //===--------------------------------------------------------------------===//
  // SIL instruction lowering
  //===--------------------------------------------------------------------===//

  bool shouldUseDispatchThunk(SILDeclRef method);

  void visitSILBasicBlock(SILBasicBlock *BB);
  void setupDebugLocationFor(SILInstruction &I, bool IsInCleanupBlock);
  void emitErrorResultVar(CanSILFunctionType FnTy,
                          SILResultInfo ErrorInfo,
                          DebugValueInst *DbgValue);
  void emitDebugInfoBeforeAllocStack(AllocStackInst *i,
                                     const TypeInfo &type,
                                     DebugTypeInfo &DbgTy);
  void emitDebugInfoAfterAllocStack(AllocStackInst *i,
                                    const TypeInfo &type,
                                    const DebugTypeInfo &DbgTy,
                                    llvm::Value *addr);
  void visitAllocStackInst(AllocStackInst *i);
  void visitAllocPackInst(AllocPackInst *i);
  void visitAllocPackMetadataInst(AllocPackMetadataInst *i);
  void visitAllocRefInst(AllocRefInst *i);
  void visitAllocRefDynamicInst(AllocRefDynamicInst *i);
  void visitAllocBoxInst(AllocBoxInst *i);

  void visitProjectBoxInst(ProjectBoxInst *i);

  void visitApplyInst(ApplyInst *i);
  void visitTryApplyInst(TryApplyInst *i);
  void visitFullApplySite(FullApplySite i);
  void visitPartialApplyInst(PartialApplyInst *i);
  void visitBuiltinInst(BuiltinInst *i);

  void visitFunctionRefBaseInst(FunctionRefBaseInst *i);
  void visitFunctionRefInst(FunctionRefInst *i);
  void visitDynamicFunctionRefInst(DynamicFunctionRefInst *i);
  void visitPreviousDynamicFunctionRefInst(PreviousDynamicFunctionRefInst *i);
  void visitAllocGlobalInst(AllocGlobalInst *i);
  void visitGlobalAddrInst(GlobalAddrInst *i);
  void visitGlobalValueInst(GlobalValueInst *i);
  void visitBaseAddrForOffsetInst(BaseAddrForOffsetInst *i);

  void visitIntegerLiteralInst(IntegerLiteralInst *i);
  void visitFloatLiteralInst(FloatLiteralInst *i);
  void visitStringLiteralInst(StringLiteralInst *i);

  void visitLoadInst(LoadInst *i);
  void visitStoreInst(StoreInst *i);
  void visitAssignInst(AssignInst *i) {
    llvm_unreachable("assign is not valid in canonical SIL");
  }
  void visitAssignOrInitInst(AssignOrInitInst *i) {
    llvm_unreachable("assign_or_init is not valid in canonical SIL");
  }
  void visitMarkUninitializedInst(MarkUninitializedInst *i) {
    llvm_unreachable("mark_uninitialized is not valid in canonical SIL");
  }
  void visitMarkFunctionEscapeInst(MarkFunctionEscapeInst *i) {
    llvm_unreachable("mark_function_escape is not valid in canonical SIL");
  }
  void visitLoadBorrowInst(LoadBorrowInst *i) {
    llvm_unreachable("unimplemented");
  }
  void visitDebugValueInst(DebugValueInst *i);
  void visitDebugStepInst(DebugStepInst *i);
  void visitRetainValueInst(RetainValueInst *i);
  void visitRetainValueAddrInst(RetainValueAddrInst *i);
  void visitCopyValueInst(CopyValueInst *i);
  void visitExplicitCopyValueInst(ExplicitCopyValueInst *i) {
    llvm_unreachable("Valid only when ownership is enabled");
  }
  void visitMoveValueInst(MoveValueInst *i) {
    auto e = getLoweredExplosion(i->getOperand());
    setLoweredExplosion(i, e);
  }
  void visitDropDeinitInst(DropDeinitInst *i) {
    llvm_unreachable("only valid in ownership SIL");
  }
  void visitMarkUnresolvedNonCopyableValueInst(
      MarkUnresolvedNonCopyableValueInst *i) {
    llvm_unreachable("Invalid in Lowered SIL");
  }
  void visitMarkUnresolvedReferenceBindingInst(
      MarkUnresolvedReferenceBindingInst *i) {
    llvm_unreachable("Invalid in Lowered SIL");
  }
  void visitCopyableToMoveOnlyWrapperValueInst(
      CopyableToMoveOnlyWrapperValueInst *i) {
    auto e = getLoweredExplosion(i->getOperand());
    setLoweredExplosion(i, e);
  }
  void visitMoveOnlyWrapperToCopyableValueInst(
      MoveOnlyWrapperToCopyableValueInst *i) {
    auto e = getLoweredExplosion(i->getOperand());
    setLoweredExplosion(i, e);
  }
  void
  visitMoveOnlyWrapperToCopyableBoxInst(MoveOnlyWrapperToCopyableBoxInst *i) {
    llvm_unreachable("OSSA instruction");
  }

  void visitIgnoredUseInst(IgnoredUseInst *i) {}

  void
  visitMoveOnlyWrapperToCopyableAddrInst(MoveOnlyWrapperToCopyableAddrInst *i) {
    auto e = getLoweredExplosion(i->getOperand());
    setLoweredExplosion(i, e);
  }
  void
  visitCopyableToMoveOnlyWrapperAddrInst(CopyableToMoveOnlyWrapperAddrInst *i) {
    auto e = getLoweredExplosion(i->getOperand());
    setLoweredExplosion(i, e);
  }
  void visitUncheckedOwnershipInst(UncheckedOwnershipInst *i) {
    llvm_unreachable("unimplemented");
  }
  void visitValueToAddressInst(ValueToAddressInst *i) {
    llvm_unreachable("value_to_address is removed by AddressLowering");
  }
  void visitMergeIsolationRegionInst(MergeIsolationRegionInst *i) {
    llvm_unreachable("Valid only when ownership is enabled");
  }

  void visitReleaseValueInst(ReleaseValueInst *i);
  void visitReleaseValueAddrInst(ReleaseValueAddrInst *i);
  void visitDestroyValueInst(DestroyValueInst *i);
  void visitAutoreleaseValueInst(AutoreleaseValueInst *i);
  void visitBeginDeallocRefInst(BeginDeallocRefInst *i);
  void visitEndInitLetRefInst(EndInitLetRefInst *i);
  void visitObjectInst(ObjectInst *i)  {
    llvm_unreachable("object instruction cannot appear in a function");
  }
  void visitVectorInst(VectorInst *i)  {
    llvm_unreachable("vector instruction cannot appear in a function");
  }
  void visitStructInst(StructInst *i);
  void visitTupleInst(TupleInst *i);
  void visitEnumInst(EnumInst *i);
  void visitInitEnumDataAddrInst(InitEnumDataAddrInst *i);
  void visitSelectEnumInst(SelectEnumInst *i);
  void visitSelectEnumAddrInst(SelectEnumAddrInst *i);
  void visitUncheckedEnumDataInst(UncheckedEnumDataInst *i);
  void visitUncheckedTakeEnumDataAddrInst(UncheckedTakeEnumDataAddrInst *i);
  void visitUncheckedInPlaceEnumDataAddrInst(UncheckedInPlaceEnumDataAddrInst *i);
  void visitUncheckedBorrowEnumDataAddrInst(UncheckedBorrowEnumDataAddrInst *i);
  void visitInjectEnumAddrInst(InjectEnumAddrInst *i);
  void visitObjCProtocolInst(ObjCProtocolInst *i);
  void visitMetatypeInst(MetatypeInst *i);
  void visitValueMetatypeInst(ValueMetatypeInst *i);
  void visitExistentialMetatypeInst(ExistentialMetatypeInst *i);
  void visitTupleExtractInst(TupleExtractInst *i);
  void visitDestructureTupleInst(DestructureTupleInst *i) {
    llvm_unreachable("unimplemented");
  }
  void visitDestructureStructInst(DestructureStructInst *i) {
    llvm_unreachable("unimplemented");
  }
  void visitTupleElementAddrInst(TupleElementAddrInst *i);
  void visitStructExtractInst(StructExtractInst *i);
  void visitStructElementAddrInst(StructElementAddrInst *i);
  void visitVectorBaseAddrInst(VectorBaseAddrInst *i);
  void visitRefElementAddrInst(RefElementAddrInst *i);
  void visitRefTailAddrInst(RefTailAddrInst *i);

  void visitClassMethodInst(ClassMethodInst *i);
  void visitSuperMethodInst(SuperMethodInst *i);
  void visitObjCMethodInst(ObjCMethodInst *i);
  void visitCOMMethodInst(COMMethodInst *i);
  void visitObjCSuperMethodInst(ObjCSuperMethodInst *i);
  void visitWitnessMethodInst(WitnessMethodInst *i);

  void visitOpenExistentialAddrInst(OpenExistentialAddrInst *i);
  void visitOpenExistentialMetatypeInst(OpenExistentialMetatypeInst *i);
  void visitOpenExistentialRefInst(OpenExistentialRefInst *i);
  void visitOpenCOMExistentialInst(OpenCOMExistentialInst *i);
  void visitOpenExistentialValueInst(OpenExistentialValueInst *i);
  void visitInitExistentialAddrInst(InitExistentialAddrInst *i);
  void visitInitExistentialValueInst(InitExistentialValueInst *i);
  void visitInitExistentialMetatypeInst(InitExistentialMetatypeInst *i);
  void visitInitExistentialRefInst(InitExistentialRefInst *i);
  void visitDeinitExistentialAddrInst(DeinitExistentialAddrInst *i);
  void visitDeinitExistentialValueInst(DeinitExistentialValueInst *i);

  void visitAllocExistentialBoxInst(AllocExistentialBoxInst *i);
  void visitOpenExistentialBoxInst(OpenExistentialBoxInst *i);
  void visitOpenExistentialBoxValueInst(OpenExistentialBoxValueInst *i);
  void visitProjectExistentialBoxInst(ProjectExistentialBoxInst *i);
  void visitDeallocExistentialBoxInst(DeallocExistentialBoxInst *i);

  void visitPackLengthInst(PackLengthInst *i);
  void visitOpenPackElementInst(OpenPackElementInst *i);
  void visitDynamicPackIndexInst(DynamicPackIndexInst *i);
  void visitPackPackIndexInst(PackPackIndexInst *i);
  void visitScalarPackIndexInst(ScalarPackIndexInst *i);
  void visitPackElementGetInst(PackElementGetInst *i);
  void visitPackElementSetInst(PackElementSetInst *i);
  void visitTuplePackElementAddrInst(TuplePackElementAddrInst *i);
  void visitTuplePackExtractInst(TuplePackExtractInst *i);

  void visitProjectBlockStorageInst(ProjectBlockStorageInst *i);
  void visitInitBlockStorageHeaderInst(InitBlockStorageHeaderInst *i);

  void visitFixLifetimeInst(FixLifetimeInst *i);
  void visitEndLifetimeInst(EndLifetimeInst *i) {
    llvm_unreachable("unimplemented");
  }
  void visitExtendLifetimeInst(ExtendLifetimeInst *i) {
    llvm_unreachable("should not exist after ownership lowering!?");
  }
  void visitDiagnoseInst(DiagnoseInst *i) {
    llvm::report_fatal_error("Raw-SIL-only, should have been eliminated by a "
                             "diagnostic pass!");
  }
  void
  visitUncheckedOwnershipConversionInst(UncheckedOwnershipConversionInst *i) {
    llvm_unreachable("unimplemented");
  }
  void visitBeginBorrowInst(BeginBorrowInst *i) {
    llvm_unreachable("unimplemented");
  }
  void visitBorrowedFromInst(BorrowedFromInst *i) {
    llvm_unreachable("unimplemented");
  }
  void visitEndBorrowInst(EndBorrowInst *i) {
    llvm_unreachable("unimplemented");
  }
  void visitStoreBorrowInst(StoreBorrowInst *i) {
    llvm_unreachable("unimplemented");
  }
  void visitBeginAccessInst(BeginAccessInst *i);
  void visitEndAccessInst(EndAccessInst *i);
  void visitBeginUnpairedAccessInst(BeginUnpairedAccessInst *i);
  void visitEndUnpairedAccessInst(EndUnpairedAccessInst *i);
  void visitUnmanagedRetainValueInst(UnmanagedRetainValueInst *i) {
    llvm_unreachable("unimplemented");
  }
  void visitUnmanagedReleaseValueInst(UnmanagedReleaseValueInst *i) {
    llvm_unreachable("unimplemented");
  }
  void visitUnmanagedAutoreleaseValueInst(UnmanagedAutoreleaseValueInst *i) {
    llvm_unreachable("unimplemented");
  }
  void visitMarkDependenceInst(MarkDependenceInst *i);
  void visitMarkDependenceAddrInst(MarkDependenceAddrInst *i);
  void visitCopyBlockInst(CopyBlockInst *i);
  void visitCopyBlockWithoutEscapingInst(CopyBlockWithoutEscapingInst *i) {
    llvm_unreachable("not valid in canonical SIL");
  }
  void visitImplicitActorToOpaqueIsolationCastInst(
      ImplicitActorToOpaqueIsolationCastInst *i);
  void visitStrongRetainInst(StrongRetainInst *i);
  void visitStrongReleaseInst(StrongReleaseInst *i);
  void visitIsUniqueInst(IsUniqueInst *i);
  void visitBeginCOWMutationInst(BeginCOWMutationInst *i);
  void visitEndCOWMutationInst(EndCOWMutationInst *i);
  void visitEndCOWMutationAddrInst(EndCOWMutationAddrInst *i);
  void visitEndFormalScopeInst(EndFormalScopeInst *i);
  void visitDestroyNotEscapedClosureInst(DestroyNotEscapedClosureInst *i);
  void visitDeallocStackInst(DeallocStackInst *i);
  void visitDeallocStackRefInst(DeallocStackRefInst *i);
  void visitDeallocPackInst(DeallocPackInst *i);
  void visitDeallocPackMetadataInst(DeallocPackMetadataInst *i);
  void visitDeallocBoxInst(DeallocBoxInst *i);
  void visitDeallocRefInst(DeallocRefInst *i);
  void visitDeallocPartialRefInst(DeallocPartialRefInst *i);

  void visitCopyAddrInst(CopyAddrInst *i);
  void visitExplicitCopyAddrInst(ExplicitCopyAddrInst *i);
  void visitMarkUnresolvedMoveAddrInst(MarkUnresolvedMoveAddrInst *mai) {
    llvm_unreachable("Valid only when ownership is enabled");
  }
  void visitTupleAddrConstructorInst(TupleAddrConstructorInst *i) {
    llvm_unreachable("Valid only in raw SIL");
  }
  void visitDestroyAddrInst(DestroyAddrInst *i);

  void visitBindMemoryInst(BindMemoryInst *i);
  void visitRebindMemoryInst(RebindMemoryInst *i);

  void visitCondFailInst(CondFailInst *i);

  void visitIncrementProfilerCounterInst(IncrementProfilerCounterInst *I);

  void visitConvertFunctionInst(ConvertFunctionInst *i);
  void visitThunkInst(ThunkInst *i) {
    llvm_unreachable(
        "Should have been lowered before IRGen by the ThunkLowering pass");
  }
  void visitConvertEscapeToNoEscapeInst(ConvertEscapeToNoEscapeInst *i);
  void visitUpcastInst(UpcastInst *i);
  void visitAddressToPointerInst(AddressToPointerInst *i);
  void visitPointerToAddressInst(PointerToAddressInst *i);
  void visitUncheckedRefCastInst(UncheckedRefCastInst *i);
  void visitUncheckedRefCastAddrInst(UncheckedRefCastAddrInst *i);
  void visitUncheckedAddrCastInst(UncheckedAddrCastInst *i);
  void visitUncheckedTrivialBitCastInst(UncheckedTrivialBitCastInst *i);
  void visitUncheckedBitwiseCastInst(UncheckedBitwiseCastInst *i);
  void visitUncheckedValueCastInst(UncheckedValueCastInst *i) {
    llvm_unreachable("Should never be seen in Lowered SIL");
  }
  void visitRefToRawPointerInst(RefToRawPointerInst *i);
  void visitRawPointerToRefInst(RawPointerToRefInst *i);
  void visitThinToThickFunctionInst(ThinToThickFunctionInst *i);
  void visitThickToObjCMetatypeInst(ThickToObjCMetatypeInst *i);
  void visitObjCToThickMetatypeInst(ObjCToThickMetatypeInst *i);
  void visitUnconditionalCheckedCastInst(UnconditionalCheckedCastInst *i);
  void visitUnconditionalCheckedCastAddrInst(UnconditionalCheckedCastAddrInst *i);
  void visitObjCMetatypeToObjectInst(ObjCMetatypeToObjectInst *i);
  void visitObjCExistentialMetatypeToObjectInst(
                                        ObjCExistentialMetatypeToObjectInst *i);
  void visitRefToBridgeObjectInst(RefToBridgeObjectInst *i);
  void visitClassifyBridgeObjectInst(ClassifyBridgeObjectInst *i);
  void visitBridgeObjectToRefInst(BridgeObjectToRefInst *i);
  void visitBridgeObjectToWordInst(BridgeObjectToWordInst *i);
  void visitValueToBridgeObjectInst(ValueToBridgeObjectInst *i);

  void visitIndexAddrInst(IndexAddrInst *i);
  void visitTailAddrInst(TailAddrInst *i);
  void visitIndexRawPointerInst(IndexRawPointerInst *i);

  void visitBeginApplyInst(BeginApplyInst *i);
  void visitEndApplyInst(EndApplyInst *i);
  void visitAbortApplyInst(AbortApplyInst *i);
  void visitEndApply(BeginApplyInst *i, EndApplyInst *ei = nullptr);

  void visitUnreachableInst(UnreachableInst *i);
  void visitBranchInst(BranchInst *i);
  void visitCondBranchInst(CondBranchInst *i);
  void visitReturnInst(ReturnInst *i);
  void visitReturnBorrowInst(ReturnBorrowInst *i) {
    llvm_unreachable("unimplemented");
  }
  void visitThrowInst(ThrowInst *i);
  void visitThrowAddrInst(ThrowAddrInst *i);
  void visitUnwindInst(UnwindInst *i);
  void visitYieldInst(YieldInst *i);
  void visitSwitchValueInst(SwitchValueInst *i);
  void visitSwitchEnumInst(SwitchEnumInst *i);
  void visitSwitchEnumAddrInst(SwitchEnumAddrInst *i);
  void visitDynamicMethodBranchInst(DynamicMethodBranchInst *i);
  void visitCheckedCastBranchInst(CheckedCastBranchInst *i);
  void visitCheckedCastAddrBranchInst(CheckedCastAddrBranchInst *i);

  void visitGetAsyncContinuationInst(GetAsyncContinuationInst *i);
  void visitGetAsyncContinuationAddrInst(GetAsyncContinuationAddrInst *i);
  void visitAwaitAsyncContinuationInst(AwaitAsyncContinuationInst *i);

  void visitHopToExecutorInst(HopToExecutorInst *i);
  void visitExtractExecutorInst(ExtractExecutorInst *i) {
    llvm_unreachable("extract_executor should never be seen in Lowered SIL");
  }

  void visitFunctionExtractIsolationInst(FunctionExtractIsolationInst *i);

  void visitKeyPathInst(KeyPathInst *I);

  void visitDifferentiableFunctionInst(DifferentiableFunctionInst *i);
  void visitLinearFunctionInst(LinearFunctionInst *i);
  void
  visitDifferentiableFunctionExtractInst(DifferentiableFunctionExtractInst *i);
  void visitLinearFunctionExtractInst(LinearFunctionExtractInst *i);
  void visitDifferentiabilityWitnessFunctionInst(
      DifferentiabilityWitnessFunctionInst *i);
  void visitSpecifyTestInst(SpecifyTestInst *i) {
    llvm_unreachable("test-only instruction in Lowered SIL?!");
  }

  void visitHasSymbolInst(HasSymbolInst *i);

  void visitTypeValueInst(TypeValueInst *i);

  void visitMakeBorrowInst(MakeBorrowInst *i);
  void visitDereferenceBorrowInst(DereferenceBorrowInst *i);
  void visitMakeAddrBorrowInst(MakeAddrBorrowInst *i);
  void visitDereferenceAddrBorrowInst(DereferenceAddrBorrowInst *i);
  void visitInitBorrowAddrInst(InitBorrowAddrInst *i);
  void visitDereferenceBorrowAddrInst(DereferenceBorrowAddrInst *i);

  void visitWeakCopyValueInst(swift::WeakCopyValueInst *i);
  void visitUnownedCopyValueInst(swift::UnownedCopyValueInst *i);
#define LOADABLE_REF_STORAGE_HELPER(Name)                                      \
  void visitRefTo##Name##Inst(RefTo##Name##Inst *i);                           \
  void visit##Name##ToRefInst(Name##ToRefInst *i);
#define COPYABLE_STORAGE_HELPER(Name)                                          \
  void visitStrongCopy##Name##ValueInst(StrongCopy##Name##ValueInst *i);
#define LOADABLE_STORAGE_HELPER(Name)                                          \
  void visitLoad##Name##Inst(Load##Name##Inst *i);                             \
  void visitStore##Name##Inst(Store##Name##Inst *i);
#define NEVER_LOADABLE_CHECKED_REF_STORAGE(Name, ...)                          \
  LOADABLE_STORAGE_HELPER(Name)                                                \
  COPYABLE_STORAGE_HELPER(Name)
#define RETAINABLE_STORAGE_HELPER(Name)                                        \
  void visitStrongRetain##Name##Inst(StrongRetain##Name##Inst *i);             \
  void visit##Name##RetainInst(Name##RetainInst *i);                           \
  void visit##Name##ReleaseInst(Name##ReleaseInst *i);
#define ALWAYS_LOADABLE_CHECKED_REF_STORAGE(Name, ...)                         \
  LOADABLE_REF_STORAGE_HELPER(Name)                                            \
  RETAINABLE_STORAGE_HELPER(Name)
#define SOMETIMES_LOADABLE_CHECKED_REF_STORAGE(Name, ...)                      \
  LOADABLE_STORAGE_HELPER(Name)                                                \
  COPYABLE_STORAGE_HELPER(Name)                                                \
  LOADABLE_REF_STORAGE_HELPER(Name)                                            \
  RETAINABLE_STORAGE_HELPER(Name)
#define UNCHECKED_REF_STORAGE(Name, ...)                                       \
  COPYABLE_STORAGE_HELPER(Name)                                                \
  LOADABLE_REF_STORAGE_HELPER(Name)
#include "swift/AST/ReferenceStorage.def"
#undef LOADABLE_REF_STORAGE_HELPER
#undef LOADABLE_STORAGE_HELPER
#undef COPYABLE_STORAGE_HELPER
#undef RETAINABLE_STORAGE_HELPER
};

} // end anonymous namespace

static AsyncContextLayout getAsyncContextLayout(IRGenSILFunction &IGF) {
  return getAsyncContextLayout(IGF.IGM, IGF.CurSILFn);
}

Explosion NativeCCEntryPointArgumentEmission::explosionForObject(
    IRGenFunction &IGF, unsigned index, SILArgument *param, SILType paramTy,
    const LoadableTypeInfo &loadableParamTI,
    const LoadableTypeInfo &loadableArgTI,
    std::function<Explosion(unsigned index, unsigned size)>
        explosionForArgument) {
  Explosion paramValues;
  // If the explosion must be passed indirectly, load the value from the
  // indirect address.
  auto &nativeSchema = loadableArgTI.nativeParameterValueSchema(IGF.IGM);
  if (nativeSchema.requiresIndirect()) {
    Explosion paramExplosion = explosionForArgument(index, 1);
    Address paramAddr =
        loadableParamTI.getAddressForPointer(paramExplosion.claimNext());
    if (loadableParamTI.getStorageType() != loadableArgTI.getStorageType())
      paramAddr = loadableArgTI.getAddressForPointer(
          IGF.Builder.CreateBitCast(paramAddr.getAddress(), IGF.IGM.PtrTy));
    loadableArgTI.loadAsTake(IGF, paramAddr, paramValues);
  } else {
    if (!nativeSchema.empty()) {
      // Otherwise, we map from the native convention to the type's explosion
      // schema.
      Explosion nativeParam;
      unsigned size = nativeSchema.size();
      Explosion paramExplosion = explosionForArgument(index, size);
      paramExplosion.transferInto(nativeParam, size);
      paramValues = nativeSchema.mapFromNative(IGF.IGM, IGF, nativeParam,
                                               param->getType());
    } else {
      assert(loadableParamTI.getSchema().empty());
    }
  }
  return paramValues;
}

namespace {
class SyncEntryPointArgumentEmission
    : public virtual EntryPointArgumentEmission {
protected:
  IRGenSILFunction &IGF;
  SILBasicBlock &entry;
  Explosion &allParamValues;
  SyncEntryPointArgumentEmission(IRGenSILFunction &IGF, SILBasicBlock &entry,
                                 Explosion &allParamValues)
      : IGF(IGF), entry(entry), allParamValues(allParamValues){};

public:
  bool requiresIndirectResult(SILType retType) override {
    auto &schema =
        IGF.IGM.getTypeInfo(retType).nativeReturnValueSchema(IGF.IGM);
    return schema.requiresIndirect();
  }
  llvm::Value *getIndirectResultForFormallyDirectResult() override {
    return allParamValues.claimNext();
  }
  llvm::Value *getIndirectResult(unsigned index) override {
    return allParamValues.claimNext();
  };
  llvm::Value *
  getNextPolymorphicParameter(GenericRequirement &requirement) override {
    return allParamValues.claimNext();
  }
  llvm::Value *getNextPolymorphicParameterAsMetadata() override {
    return allParamValues.claimNext();
  }
};
class AsyncEntryPointArgumentEmission
    : public virtual EntryPointArgumentEmission {
protected:
  IRGenSILFunction &IGF;
  SILBasicBlock &entry;
  Explosion &allParamValues;
  AsyncEntryPointArgumentEmission(IRGenSILFunction &IGF, SILBasicBlock &entry,
                                  Explosion &allParamValues)
      : IGF(IGF), entry(entry), allParamValues(allParamValues){};
};

class COrObjCEntryPointArgumentEmission
    : public virtual EntryPointArgumentEmission {};

class SyncCOrObjCEntryPointArgumentEmission
    : public SyncEntryPointArgumentEmission,
      public COrObjCEntryPointArgumentEmission {
public:
  SyncCOrObjCEntryPointArgumentEmission(IRGenSILFunction &_IGF,
                                        SILBasicBlock &_entry,
                                        Explosion &_allParamValues)
      : SyncEntryPointArgumentEmission(_IGF, _entry, _allParamValues){};

  bool requiresIndirectResult(SILType retType) override {
    return SyncEntryPointArgumentEmission::requiresIndirectResult(retType);
  }
  llvm::Value *getIndirectResultForFormallyDirectResult() override {
    return SyncEntryPointArgumentEmission::
        getIndirectResultForFormallyDirectResult();
  }
  llvm::Value *getIndirectResult(unsigned index) override {
    return SyncEntryPointArgumentEmission::getIndirectResult(index);
  }
  llvm::Value *
  getNextPolymorphicParameter(GenericRequirement &requirement) override {
    return SyncEntryPointArgumentEmission::getNextPolymorphicParameter(
        requirement);
  }
  llvm::Value *getNextPolymorphicParameterAsMetadata() override {
    return SyncEntryPointArgumentEmission::
        getNextPolymorphicParameterAsMetadata();
  }
};

class SyncNativeCCEntryPointArgumentEmission final
    : public NativeCCEntryPointArgumentEmission,
      public SyncEntryPointArgumentEmission {
public:
  SyncNativeCCEntryPointArgumentEmission(IRGenSILFunction &_IGF,
                                         SILBasicBlock &_entry,
                                         Explosion &_allParamValues)
      : SyncEntryPointArgumentEmission(_IGF, _entry, _allParamValues){};

  bool requiresIndirectResult(SILType retType) override {
    return SyncEntryPointArgumentEmission::requiresIndirectResult(retType);
  }
  llvm::Value *getIndirectResultForFormallyDirectResult() override {
    return SyncEntryPointArgumentEmission::
        getIndirectResultForFormallyDirectResult();
  }
  llvm::Value *getIndirectResult(unsigned index) override {
    return SyncEntryPointArgumentEmission::getIndirectResult(index);
  }
  llvm::Value *
  getNextPolymorphicParameter(GenericRequirement &requirement) override {
    return SyncEntryPointArgumentEmission::getNextPolymorphicParameter(
        requirement);
  }
  llvm::Value *getNextPolymorphicParameterAsMetadata() override {
    return SyncEntryPointArgumentEmission::
        getNextPolymorphicParameterAsMetadata();
  }

  llvm::Value *getCallerErrorResultArgument() override {
    return allParamValues.takeLast();
  }
  llvm::Value *getCallerTypedErrorResultArgument() override {
    return allParamValues.takeLast();
  }
  void mapAsyncParameters() override{/* nothing to map*/};
  llvm::Value *getContext() override { return allParamValues.takeLast(); }
  Explosion getArgumentExplosion(unsigned index, unsigned size) override {
    assert(size > 0);
    Explosion result;
    allParamValues.transferInto(result, size);
    return result;
  }
  llvm::Value *getSelfWitnessTable() override {
    return allParamValues.takeLast();
  }
  llvm::Value *getSelfMetadata() override { return allParamValues.takeLast(); }
  llvm::Value *getCoroutineBuffer() override {
    return allParamValues.claimNext();
  }
  llvm::Value *getCoroutineAllocator() override {
    return allParamValues.claimNext();
  }
};

class AsyncNativeCCEntryPointArgumentEmission final
    : public NativeCCEntryPointArgumentEmission,
      public AsyncEntryPointArgumentEmission {
  llvm::Value *context = nullptr;
  /*const*/ AsyncContextLayout layout;
  Address dataAddr;

  Explosion loadExplosion(ElementLayout layout) {
    Address addr = layout.project(IGF, dataAddr, /*offsets*/ std::nullopt);
    auto &ti = cast<LoadableTypeInfo>(layout.getType());
    Explosion explosion;
    ti.loadAsTake(IGF, addr, explosion);
    return explosion;
  }
  llvm::Value *loadValue(ElementLayout layout) {
    auto explosion = loadExplosion(layout);
    return explosion.claimNext();
  }

public:
  AsyncNativeCCEntryPointArgumentEmission(IRGenSILFunction &IGF,
                                          SILBasicBlock &entry,
                                          Explosion &allParamValues)
      : AsyncEntryPointArgumentEmission(IGF, entry, allParamValues),
        layout(getAsyncContextLayout(IGF)){};

  void mapAsyncParameters() override {
    context = allParamValues.claimNext();
    dataAddr = layout.emitCastTo(IGF, context);
  };

  llvm::Value *getCallerErrorResultArgument() override {
    llvm_unreachable("should not be used");
  }
  // Claimed lazily off the back; emitEntryPointArgumentsNativeCC binds the
  // context first so this lands on the indirect error slot.
  llvm::Value *getCallerTypedErrorResultArgument() override {
    return allParamValues.takeLast();
  }
  llvm::Value *getContext() override { return allParamValues.takeLast(); }
  Explosion getArgumentExplosion(unsigned index, unsigned size) override {
    assert(size > 0);
    Explosion result;
    allParamValues.transferInto(result, size);
    return result;
  }
  bool requiresIndirectResult(SILType retType) override {
    auto &schema =
        IGF.IGM.getTypeInfo(retType).nativeReturnValueSchema(IGF.IGM);
    return schema.requiresIndirect();
  }
  llvm::Value *getIndirectResultForFormallyDirectResult() override {
    return allParamValues.claimNext();
  }
  llvm::Value *
  getNextPolymorphicParameter(GenericRequirement &requirement) override {
    return allParamValues.claimNext();
  }
  llvm::Value *getNextPolymorphicParameterAsMetadata() override {
    return allParamValues.claimNext();
  }
  llvm::Value *getIndirectResult(unsigned index) override {
    return allParamValues.claimNext();
  };
  llvm::Value *getSelfWitnessTable() override {
    return allParamValues.takeLast();
  }
  llvm::Value *getSelfMetadata() override { return allParamValues.takeLast(); }
  llvm::Value *getCoroutineBuffer() override {
    llvm_unreachable(
        "async functions do not use a fixed size coroutine buffer");
  }
  llvm::Value *getCoroutineAllocator() override {
    llvm_unreachable("async coroutines aren't supported");
  }
};

std::unique_ptr<NativeCCEntryPointArgumentEmission>
getNativeCCEntryPointArgumentEmission(IRGenSILFunction &IGF,
                                      SILBasicBlock &entry,
                                      Explosion &allParamValues) {
  if (IGF.CurSILFn->isAsync()) {
    return std::make_unique<AsyncNativeCCEntryPointArgumentEmission>(
        IGF, entry, allParamValues);
  } else {
    return std::make_unique<SyncNativeCCEntryPointArgumentEmission>(
        IGF, entry, allParamValues);
  }
}
std::unique_ptr<COrObjCEntryPointArgumentEmission>
getCOrObjCEntryPointArgumentEmission(IRGenSILFunction &IGF,
                                     SILBasicBlock &entry,
                                     Explosion &allParamValues) {
  if (IGF.CurSILFn->isAsync()) {
    llvm_unreachable("unsupported");
  } else {
    return std::make_unique<SyncCOrObjCEntryPointArgumentEmission>(
        IGF, entry, allParamValues);
  }
}
} // end anonymous namespace

void LoweredValue::getExplosion(IRGenFunction &IGF, SILType type,
                                Explosion &ex) const {
  switch (kind) {
  case Kind::Address:
    ex.add(Storage.get<Address>(kind).getAddress());
    return;

  case Kind::StackAddress:
    ex.add(Storage.get<StackAddress>(kind).getAddressPointer());
    return;

  case Kind::DynamicallyEnforcedAddress:
  case Kind::CoroutineState:
    llvm_unreachable("not a value");

  case Kind::ExplosionVector:
    ex.add(Storage.get<ExplosionVector>(kind));
    return;

  case Kind::SingletonExplosion:
    ex.add(Storage.get<SingletonExplosion>(kind));
    return;

  case Kind::EmptyExplosion:
    return;

  case Kind::OwnedAddress:
    ex.add(Storage.get<OwnedAddress>(kind).getOwner());
    return;

  case Kind::FunctionPointer:
    ex.add(Storage.get<FunctionPointer>(kind)
                  .getExplosionValue(IGF, type.castTo<SILFunctionType>()));
    return;

  case Kind::ObjCMethod:
    ex.add(Storage.get<ObjCMethod>(kind).getExplosionValue(IGF));
    return;
  }
  llvm_unreachable("bad kind");
}

llvm::Value *LoweredValue::getSingletonExplosion(IRGenFunction &IGF,
                                                 SILType type) const {
  switch (kind) {
  case Kind::Address:
  case Kind::StackAddress:
  case Kind::DynamicallyEnforcedAddress:
  case Kind::CoroutineState:
    llvm_unreachable("not a value");

  case Kind::EmptyExplosion:
  case Kind::ExplosionVector:
    llvm_unreachable("not a singleton explosion");

  case Kind::SingletonExplosion:
    return Storage.get<SingletonExplosion>(kind);

  case Kind::OwnedAddress:
    return Storage.get<OwnedAddress>(kind).getOwner();

  case Kind::FunctionPointer:
    return Storage.get<FunctionPointer>(kind)
                  .getExplosionValue(IGF, type.castTo<SILFunctionType>());

  case Kind::ObjCMethod:
    return Storage.get<ObjCMethod>(kind).getExplosionValue(IGF);
  }
  llvm_unreachable("bad kind");
}

IRGenSILFunction::IRGenSILFunction(IRGenModule &IGM, SILFunction *f,
                                   llvm::Function *llvmF)
    : IRGenFunction(IGM, llvmF,
                    f->isPerformanceConstraint(),
                    f->getOptimizationMode(), f->getDebugScope(),
                    f->getLocation()),
      CurSILFn(f) {
  // Apply sanitizer attributes to the function.
  // TODO: Check if the function is supposed to be excluded from ASan either by
  // being in the external file or via annotations.
  if (IGM.IRGen.Opts.Sanitizers & SanitizerKind::Address)
    CurFn->addFnAttr(llvm::Attribute::SanitizeAddress);
  if (IGM.IRGen.Opts.Sanitizers & SanitizerKind::MemTagStack)
    CurFn->addFnAttr(llvm::Attribute::SanitizeMemTag);
  if (IGM.IRGen.Opts.Sanitizers & SanitizerKind::Thread) {
    auto declContext = f->getDeclContext();
    if (isa_and_nonnull<DestructorDecl>(declContext)) {
      // Do not report races in deinit and anything called from it
      // because TSan does not observe synchronization between retain
      // count dropping to '0' and the object deinitialization.
      CurFn->addFnAttr("sanitize_thread_no_checking_at_run_time");
    } else {
      CurFn->addFnAttr(llvm::Attribute::SanitizeThread);
    }
  }

  // If we have @_semantics("use_frame_pointer"), force the use of a
  // frame pointer for this function.
  if (f->hasSemanticsAttr(semantics::USE_FRAME_POINTER))
    CurFn->addFnAttr("frame-pointer", "all");

  IGM.addTargetAttrFunctionAttributes(CurFn, f->targetFeatures());

  // Disable inlining of coroutine functions until we split.
  if (f->getLoweredFunctionType()->isCoroutine()) {
    CurFn->addFnAttr(llvm::Attribute::NoInline);
  }

  // Mark as 'nounwind' to avoid referencing exception personality symbols, this
  // is okay even with C++ interop on because the landinpads are trapping.
  if (IGM.Context.LangOpts.hasFeature(Feature::Embedded)) {
    CurFn->addFnAttr(llvm::Attribute::NoUnwind);
  }

  auto optMode = f->getOptimizationMode();
  if (optMode != OptimizationMode::NotSet &&
      optMode != f->getModule().getOptions().OptMode) {
    if (optMode == OptimizationMode::NoOptimization) {
      CurFn->addFnAttr(llvm::Attribute::OptimizeNone);
      // LLVM requires noinline attribute along with optnone
      CurFn->addFnAttr(llvm::Attribute::NoInline);
    }
    if (optMode == OptimizationMode::ForSize) {
      CurFn->addFnAttr(llvm::Attribute::OptimizeForSize);
    }
    // LLVM doesn't have an attribute for -O
  }

  if (!IGM.IRGen.Opts.UseSampleProfile.empty()) {
    // This attribute helps in LTO situations: https://reviews.llvm.org/D79959
    CurFn->addFnAttr("use-sample-profile");
  }

  // Emit the thunk that calls the previous implementation if this is a dynamic
  // replacement.
  if (f->getDynamicallyReplacedFunction()) {
    IGM.emitDynamicReplacementOriginalFunctionThunk(f);
  }

  if (f->isDynamicallyReplaceable() && !f->isAsync()) {
    IGM.createReplaceableProlog(*this, f);
  }
}

IRGenSILFunction::~IRGenSILFunction() {
  assert(Builder.hasPostTerminatorIP() && "did not terminate BB?!");
  LLVM_DEBUG(CurFn->print(llvm::dbgs()));
}

template<typename ValueVector>
static void emitPHINodesForType(IRGenSILFunction &IGF, SILType type,
                                const TypeInfo &ti, unsigned predecessors,
                                ValueVector &phis) {
  if (type.isAddress()) {
    phis.push_back(IGF.Builder.CreatePHI(IGF.IGM.PtrTy, predecessors));
  } else {
    // PHIs are always emitted with maximal explosion.
    ExplosionSchema schema = ti.getSchema();
    for (auto &elt : schema) {
      if (elt.isScalar())
        phis.push_back(
                   IGF.Builder.CreatePHI(elt.getScalarType(), predecessors));
      else
        phis.push_back(IGF.Builder.CreatePHI(IGF.IGM.PtrTy, predecessors));
    }
  }
}

/// Returns true if \p bb is a case destination of a switch_enum which is its
/// only predecessor. The switch_enum binds the payload argument of such a block
/// directly, so it needs neither phi nodes nor a waypoint block.
static bool isSingleSwitchEnumCaseDest(SILBasicBlock *bb) {
  if (bb->args_empty()) {
    return false;
  }
  auto *predBB = bb->getSinglePredecessorBlock();
  if (!predBB || predBB == bb) {
    return false;
  }
  auto *sei = dyn_cast<SwitchEnumInst>(predBB->getTerminator());
  return sei && (!sei->hasDefault() || sei->getDefaultBB() != bb);
}

static PHINodeVector
emitPHINodesForBBArgs(IRGenSILFunction &IGF,
                      SILBasicBlock *silBB,
                      llvm::BasicBlock *llBB) {
  PHINodeVector phis;
  if (isSingleSwitchEnumCaseDest(silBB)) {
    return phis;
  }

  unsigned predecessors = std::distance(silBB->pred_begin(), silBB->pred_end());

  IGF.Builder.SetInsertPoint(llBB);
  if (IGF.IGM.DebugInfo) {
    // Use the location of the first instruction in the basic block
    // for the φ-nodes.
    if (!silBB->empty()) {
      SILInstruction &I = *silBB->begin();
      auto DS = I.getDebugScope();
      assert(DS);
      IGF.IGM.DebugInfo->setCurrentLoc(IGF.Builder, DS, I.getLoc());
    }
  }

  for (SILArgument *arg : make_range(silBB->args_begin(), silBB->args_end())) {
    size_t first = phis.size();

    const TypeInfo &ti = IGF.getTypeInfo(arg->getType());

    emitPHINodesForType(IGF, arg->getType(), ti, predecessors, phis);
    if (arg->getType().isAddress()) {
      IGF.setLoweredAddress(arg,
                            ti.getAddressForPointer(phis.back()));
    } else {
      Explosion argValue;
      for (llvm::PHINode *phi :
               swift::make_range(phis.begin()+first, phis.end()))
        argValue.add(phi);
      IGF.setLoweredExplosion(arg, argValue);
    }
  }

  // Since we return to the entry of the function, reset the location.
  if (IGF.IGM.DebugInfo)
    IGF.IGM.DebugInfo->clearLoc(IGF.Builder);

  return phis;
}

static void addIncomingExplosionToPHINodes(IRGenSILFunction &IGF,
                                           LoweredBB &lbb,
                                           unsigned &phiIndex,
                                           Explosion &argValue);

// TODO: Handle this during SIL AddressLowering.
static ArrayRef<SILArgument *> emitEntryPointIndirectReturn(
    EntryPointArgumentEmission &emission, IRGenSILFunction &IGF,
    SILBasicBlock *entry, CanSILFunctionType funcTy,
    llvm::function_ref<bool(SILType)> requiresIndirectResult) {
  // Map an indirect return for a type SIL considers loadable but still
  // requires an indirect return at the IR level.
  SILFunctionConventions fnConv(funcTy, IGF.IGM.silConv);
  SILType directResultType = IGF.CurSILFn->mapTypeIntoEnvironment(
      fnConv.getSILResultType(IGF.IGM.getMaximalTypeExpansionContext()));

  if (fnConv.hasAddressResult()) {
    return entry->getArguments();
  }

  if (requiresIndirectResult(directResultType)) {
    auto &paramTI = IGF.IGM.getTypeInfo(directResultType);
    auto &retTI =
        IGF.IGM.getTypeInfo(IGF.getLoweredTypeInContext(directResultType));
    auto ptr = emission.getIndirectResultForFormallyDirectResult();
    if (paramTI.getStorageType() != retTI.getStorageType()) {
      assert(directResultType.getASTType()->hasOpaqueArchetype());
      ptr = IGF.Builder.CreateBitCast(ptr, IGF.IGM.PtrTy);
    }
    IGF.IndirectReturn = retTI.getAddressForPointer(ptr);
  }

  auto bbargs = entry->getArguments();

  // Map the indirect returns if present.
  unsigned numIndirectResults = fnConv.getNumIndirectSILResults();
  unsigned idx = 0;
  for (auto indirectResultType : fnConv.getIndirectSILResultTypes(
           IGF.IGM.getMaximalTypeExpansionContext())) {
    SILArgument *ret = bbargs[idx];
    auto inContextResultType =
        IGF.CurSILFn->mapTypeIntoEnvironment(indirectResultType);
    auto &retTI = IGF.IGM.getTypeInfo(ret->getType());
    auto &paramTI = IGF.IGM.getTypeInfo(inContextResultType);

    // The parameter's type might be different due to looking through opaque
    // archetypes or for non-fixed types (llvm likes to do type based analysis
    // for sret arguments and so we use opaque storage types for them).
    llvm::Value *ptr = emission.getIndirectResult(idx);
    bool isFixedSize = isa<FixedTypeInfo>(paramTI);
    if (paramTI.getStorageType() != retTI.getStorageType() || !isFixedSize) {
      assert(!isFixedSize ||
             inContextResultType.getASTType()->hasOpaqueArchetype());
      ptr = IGF.Builder.CreateBitCast(ptr, IGF.IGM.PtrTy);
    }
    auto addr = retTI.getAddressForPointer(ptr);
    IGF.setLoweredAddress(ret, addr);
    ++idx;
  }
  assert(numIndirectResults == idx);

  return bbargs.slice(numIndirectResults);
}

template <typename ExplosionForArgument>
static void bindParameter(IRGenSILFunction &IGF,
                          NativeCCEntryPointArgumentEmission &emission,
                          unsigned index, SILArgument *param, SILType paramTy,
                          ExplosionForArgument explosionForArgument) {
  // Pull out the parameter value and its formal type.
  auto &paramTI = IGF.getTypeInfo(IGF.CurSILFn->mapTypeIntoEnvironment(paramTy));
  auto &argTI = IGF.getTypeInfo(param->getType());

  // If the SIL parameter isn't passed indirectly, we need to map it
  // to an explosion.
  if (param->getType().isObject()) {
    auto &loadableParamTI = cast<LoadableTypeInfo>(paramTI);
    auto &loadableArgTI = cast<LoadableTypeInfo>(argTI);
    auto paramValues =
        emission.explosionForObject(IGF, index, param, paramTy, loadableParamTI,
                                    loadableArgTI, explosionForArgument);
    IGF.setLoweredExplosion(param, paramValues);
    return;
  }

  // Okay, the type is passed indirectly in SIL, so we need to map
  // it to an address.
  // FIXME: that doesn't mean we should physically pass it
  // indirectly at this resilience expansion. An @in or @in_guaranteed parameter
  // could be passed by value in the right resilience domain.
  Explosion paramExplosion = explosionForArgument(index, 1);
  auto ptr = paramExplosion.claimNext();
  if (paramTI.getStorageType() != argTI.getStorageType()) {
    ptr = IGF.Builder.CreateBitCast(ptr, IGF.IGM.PtrTy);
  }
  Address paramAddr = argTI.getAddressForPointer(ptr);
  IGF.setLoweredAddress(param, paramAddr);
}

/// Emit entry point arguments for a SILFunction with the Swift calling
/// convention.
static void emitEntryPointArgumentsNativeCC(IRGenSILFunction &IGF,
                                            SILBasicBlock *entry,
                                            Explosion &allParamValues) {
  auto emission =
      getNativeCCEntryPointArgumentEmission(IGF, *entry, allParamValues);
  auto funcTy = IGF.CurSILFn->getLoweredFunctionType();

  // Coroutine context should be the first parameter.
  // Indirect returns (if present) follow it.
  switch (funcTy->getCoroutineKind()) {
  case SILCoroutineKind::None:
    break;
  case SILCoroutineKind::YieldOnce2:
    emitYieldOnce2CoroutineEntry(IGF, LinkEntity::forSILFunction(IGF.CurSILFn),
                                 funcTy, *emission);
    break;
  case SILCoroutineKind::YieldOnce:
    emitYieldOnceCoroutineEntry(IGF, funcTy, *emission);
    break;
  case SILCoroutineKind::YieldMany:
    emitYieldManyCoroutineEntry(IGF, funcTy, *emission);
    break;
  }

  // Map the indirect return if present.
  ArrayRef<SILArgument *> params = emitEntryPointIndirectReturn(
      *emission, IGF, entry, funcTy, [&](SILType retType) -> bool {
        return emission->requiresIndirectResult(retType);
      });

  // Map the async context parameters if present.
  emission->mapAsyncParameters();

  // The witness method CC passes Self as a final argument.
  WitnessMetadata witnessMetadata;
  if (funcTy->getRepresentation() == SILFunctionTypeRepresentation::WitnessMethod) {
    collectTrailingWitnessMetadata(IGF, *IGF.CurSILFn, *emission,
                                   witnessMetadata);
  }

  SILFunctionConventions fnConv(funcTy, IGF.IGM.silConv);

  // Bind the self/context parameter, the last parameter of the async entry
  // signature. Factored out so async binds it before popping the error result
  // and the sync path after; returns true if it bound or claimed the context.
  auto bindContextParameter = [&]() -> bool {
    if (hasSelfContextParameter(funcTy)) {
      SILArgument *selfParam = params.back();
      params = params.drop_back();
      bindParameter(
          IGF, *emission, 0, selfParam,
          fnConv.getSILArgumentType(fnConv.getNumSILArguments() - 1,
                                    IGF.IGM.getMaximalTypeExpansionContext()),
          [&](unsigned startIndex, unsigned size) {
            assert(size == 1);
            Explosion selfTemp;
            selfTemp.add(emission->getContext());
            return selfTemp;
          });
    } else if ((!funcTy->isAsync() && funcTy->hasErrorResult()) ||
               funcTy->getRepresentation() ==
                   SILFunctionTypeRepresentation::Thick) {
      // Even without a 'self', an error result (sync) or a thick context still
      // occupies a context slot here.
      llvm::Value *contextPtr = emission->getContext();
      (void)contextPtr;
      assert(contextPtr->getType() == IGF.IGM.RefCountedPtrTy);
    } else {
      return false;
    }
    return true;
  };

  bool boundContextParameter = false;

  if (funcTy->isAsync()) {
    emitAsyncFunctionEntry(IGF, getAsyncContextLayout(IGF.IGM, IGF.CurSILFn),
                           LinkEntity::forSILFunction(IGF.CurSILFn),
                           Signature::forAsyncEntry(
                               IGF.IGM, funcTy,
                               FunctionPointerKind::defaultAsync())
                               .getAsyncContextIndex());
    if (IGF.CurSILFn->isDynamicallyReplaceable()) {
      IGF.IGM.createReplaceableProlog(IGF, IGF.CurSILFn);
      // Remap the entry block.
      IGF.LoweredBBs[&*IGF.CurSILFn->begin()] = LoweredBB(IGF.Builder.GetInsertBlock(), {});
    }
    // Bind the context before the error result is popped below.
    boundContextParameter = bindContextParameter();
  }

  // Bind the error result by popping it off the parameter list.
  if (funcTy->hasErrorResult()) {
    auto errorType =
        fnConv.getSILErrorType(IGF.IGM.getMaximalTypeExpansionContext());
    auto inContextErrorType =
      IGF.CurSILFn->mapTypeIntoEnvironment(errorType);
    bool isTypedError = fnConv.isTypedError();
    bool isIndirectError = fnConv.hasIndirectSILErrorResults();

    if (isTypedError && !isIndirectError) {
      auto resultType =
          fnConv.getSILResultType(IGF.IGM.getMaximalTypeExpansionContext());
      auto inContextResultType = IGF.CurSILFn->mapTypeIntoEnvironment(resultType);
      auto &resultTI =
          cast<FixedTypeInfo>(IGF.getTypeInfo(inContextResultType));
      auto &errorTI = cast<FixedTypeInfo>(IGF.getTypeInfo(inContextErrorType));
      auto &native = resultTI.nativeReturnValueSchema(IGF.IGM);
      auto &nativeError = errorTI.nativeReturnValueSchema(IGF.IGM);
      if (fnConv.hasIndirectSILResults() || native.requiresIndirect() ||
          nativeError.shouldReturnTypedErrorIndirectly()) {
        IGF.setCallerTypedErrorResultSlot(
            Address(emission->getCallerTypedErrorResultArgument(),
                    errorTI.getStorageType(), errorTI.getFixedAlignment()));
      }
    } else if (isTypedError && isIndirectError) {
      auto &errorTI = IGF.getTypeInfo(inContextErrorType);
      auto ptr = emission->getCallerTypedErrorResultArgument();
      auto addr = errorTI.getAddressForPointer(ptr);
      auto indirectErrorArgIdx = fnConv.getNumIndirectSILResults();
      auto errorArg = entry->getArguments()[indirectErrorArgIdx];
      IGF.setLoweredAddress(errorArg, addr);
      params = params.slice(1);
    }

    if (!funcTy->isAsync()) {
      auto &errorTI = IGF.getTypeInfo(inContextErrorType);
      IGF.setCallerErrorResultSlot(
        Address(emission->getCallerErrorResultArgument(),
                isTypedError ? IGF.IGM.Int8PtrTy :
                               cast<FixedTypeInfo>(errorTI).getStorageType(),
                IGF.IGM.getPointerAlignment()));
    }
  }

  // Sync path: bind the context after the error result (async bound it above).
  if (!funcTy->isAsync())
    boundContextParameter = bindContextParameter();


  if (!boundContextParameter &&
      isKeyPathAccessorRepresentation(funcTy->getRepresentation())) {
    auto genericEnv = IGF.CurSILFn->getGenericEnvironment();
    SmallVector<GenericRequirement, 4> requirements;
    CanGenericSignature genericSig;
    if (genericEnv) {
      genericSig = IGF.CurSILFn->getGenericSignature().getCanonicalSignature();
      enumerateGenericSignatureRequirements(genericSig,
        [&](GenericRequirement reqt) { requirements.push_back(reqt); });
    }

    unsigned baseIndexOfIndicesArguments;
    unsigned numberOfIndicesArguments;
    switch (funcTy->getRepresentation()) {
    case SILFunctionTypeRepresentation::KeyPathAccessorGetter:
      baseIndexOfIndicesArguments = 1;
      numberOfIndicesArguments = 1;
      break;
    case SILFunctionTypeRepresentation::KeyPathAccessorSetter:
      baseIndexOfIndicesArguments = 2;
      numberOfIndicesArguments = 1;
      break;
    case SILFunctionTypeRepresentation::KeyPathAccessorEquals:
      baseIndexOfIndicesArguments = 0;
      numberOfIndicesArguments = 2;
      break;
    case SILFunctionTypeRepresentation::KeyPathAccessorHash:
      baseIndexOfIndicesArguments = 0;
      numberOfIndicesArguments = 1;
      break;
    default:
      llvm_unreachable("unhandled keypath accessor representation");
    }

    llvm::Value *componentArgsBufSize = allParamValues.takeLast();
    llvm::Value *componentArgsBuf = nullptr;
    bool hasSubscriptIndices = params.size() > baseIndexOfIndicesArguments;

    // Bind the indices arguments if present.
    if (hasSubscriptIndices) {
      assert(baseIndexOfIndicesArguments + numberOfIndicesArguments == params.size());

      for (unsigned i = 0; i < numberOfIndicesArguments; ++i) {
        SILArgument *indicesArg = params[baseIndexOfIndicesArguments + i];
        componentArgsBuf = allParamValues.takeLast();
        bindParameter(
            IGF, *emission, baseIndexOfIndicesArguments + i, indicesArg,
            fnConv.getSILArgumentType(baseIndexOfIndicesArguments + i,
                                    IGF.IGM.getMaximalTypeExpansionContext()),
            [&](unsigned startIndex, unsigned size) {
              assert(size == 1);
              Explosion indicesTemp;
              auto castedIndices =
                  IGF.Builder.CreateBitCast(componentArgsBuf, IGF.IGM.PtrTy);
              indicesTemp.add(castedIndices);
              return indicesTemp;
            });
      }
      params = params.drop_back(numberOfIndicesArguments);
    } else {
      // Discard the trailing unbound LLVM IR arguments.
      for (unsigned i = 0; i < numberOfIndicesArguments; ++i) {
        componentArgsBuf = allParamValues.takeLast();
      }
    }
    bindPolymorphicArgumentsFromComponentIndices(
        IGF, genericEnv, requirements, componentArgsBuf, componentArgsBufSize,
        hasSubscriptIndices);
  }

  // Map the remaining SIL parameters to LLVM parameters.
  unsigned i = 0;
  for (SILArgument *param : params) {
    auto argIdx = fnConv.getSILArgIndexOfFirstParam() + i;
    bindParameter(IGF, *emission, i, param,
                  fnConv.getSILArgumentType(
                      argIdx, IGF.IGM.getMaximalTypeExpansionContext()),
                  [&](unsigned index, unsigned size) {
                    return emission->getArgumentExplosion(index, size);
                  });
    ++i;
  }

  // Bind polymorphic arguments.  This can only be done after binding
  // all the value parameters.
  // Polymorphic parameters in KeyPath accessors are already bound above
  if (hasPolymorphicParameters(funcTy) &&
      !isKeyPathAccessorRepresentation(funcTy->getRepresentation())) {
    emitPolymorphicParameters(
        IGF, *IGF.CurSILFn, *emission, &witnessMetadata,
        [&](unsigned paramIndex) -> llvm::Value * {
          SILValue parameter =
              IGF.CurSILFn->getArgumentsWithoutIndirectResults()[paramIndex];
          return IGF.getLoweredSingletonExplosion(parameter);
        });
  }
  assert(allParamValues.empty() && "didn't claim all parameters!");
}

/// Emit entry point arguments for the parameters of a C function, or the
/// method parameters of an ObjC method.
static void emitEntryPointArgumentsCOrObjC(IRGenSILFunction &IGF,
                                           SILBasicBlock *entry,
                                           Explosion &params,
                                           CanSILFunctionType funcTy) {
  auto emission = getCOrObjCEntryPointArgumentEmission(IGF, *entry, params);
  // First, lower the method type.
  ForeignFunctionInfo foreignInfo = IGF.IGM.getForeignFunctionInfo(funcTy);
  assert(foreignInfo.ClangInfo);
  auto &FI = *foreignInfo.ClangInfo;

  // Okay, start processing the parameters explosion.

  // A C++ method takes `this` first. The Microsoft ABI passes it even before
  // an indirect result, so claim it now in that case.
  bool isCXXMethod = IGF.CurSILFn->getRepresentation() ==
                     SILFunctionTypeRepresentation::CXXMethod;
  llvm::Value *thisValue = nullptr;
  if (isCXXMethod && FI.getReturnInfo().isIndirect() &&
      FI.getReturnInfo().isSRetAfterThis())
    thisValue = params.claimNext();

  // First, claim all the indirect results.
  ArrayRef<SILArgument *> args = emitEntryPointIndirectReturn(
      *emission, IGF, entry, funcTy, [&](SILType directResultType) -> bool {
        // Indirect at the IR level but direct at the SIL level.
        return FI.getReturnInfo().isIndirect() &&
               !funcTy->hasIndirectFormalResults();
      });

  unsigned nextArgTyIdx = 0;

  // Handle the `this` argument of a C++ method. SIL passes `self` last; bind
  // it to the `this` pointer.
  if (isCXXMethod) {
    SILArgument *selfArg = args.back();
    args = args.slice(0, args.size() - 1);

    if (!thisValue)
      thisValue = params.claimNext();
    if (selfArg->getType().isAddress()) {
      // The `self` of a value type is passed indirectly: `this` is its
      // address.
      const auto &selfTI = IGF.getTypeInfo(selfArg->getType());
      IGF.setLoweredAddress(selfArg, Address(thisValue, selfTI.getStorageType(),
                                             selfTI.getBestKnownAlignment()));
    } else {
      // The `self` of a foreign reference type is a reference to the C++
      // object: `this` is its value.
      ASSERT(selfArg->getType().isForeignReferenceType() &&
             "direct C++ method self must be a foreign reference");
      Explosion self;
      self.add(thisValue);
      IGF.setLoweredExplosion(selfArg, self);
    }

    // Skip `this` when handling the explicit arguments below.
    nextArgTyIdx = 1;
  }

  // COM puts self first in the foreign ABI, while SIL puts it last.
  if (funcTy->getRepresentation() == SILFunctionTypeRepresentation::COMMethod) {
    SILArgument *selfArg = args.back();
    args = args.drop_back();
    auto *selfValue = params.claimNext();
    if (selfArg->getType().isAddress()) {
      auto storage = IGF.createAlloca(
          IGF.IGM.Int8PtrTy, IGF.IGM.getPointerAlignment(), "com.self");
      IGF.Builder.CreateStore(selfValue, storage);
      IGF.setLoweredAddress(selfArg, storage);
    } else {
      Explosion self;
      self.add(selfValue);
      IGF.setLoweredExplosion(selfArg, self);
    }
    nextArgTyIdx = 1;
  } else if (IGF.CurSILFn->getRepresentation() ==
             SILFunctionTypeRepresentation::ObjCMethod) {
    // Claim the self argument from the end of the formal arguments.
    SILArgument *selfArg = args.back();
    args = args.slice(0, args.size() - 1);

    // Set the lowered explosion for the self argument.
    auto &selfTI = cast<LoadableTypeInfo>(IGF.getTypeInfo(selfArg->getType()));
    auto selfSchema = selfTI.getSchema();
    assert(selfSchema.size() == 1 && "Expected self to be a single element!");

    auto *selfValue = params.claimNext();
    auto *bodyType = selfSchema.begin()->getScalarType();
    if (selfValue->getType() != bodyType)
      selfValue = IGF.coerceValue(selfValue, bodyType, IGF.IGM.DataLayout);

    Explosion self;
    self.add(selfValue);
    IGF.setLoweredExplosion(selfArg, self);

    // Discard the implicit _cmd argument.
    params.claimNext();

    // We've handled the self and _cmd arguments, so when we deal with
    // generating explosions for the remaining arguments we can skip
    // these.
    nextArgTyIdx = 2;
  }

  assert(args.size() == (FI.arg_size() - nextArgTyIdx) &&
         "Number of arguments not equal to number of argument types!");

  // Generate lowered explosions for each explicit argument.
  for (auto i : indices(args)) {
    SILArgument *arg = args[i];
    auto argTyIdx = i + nextArgTyIdx;
    auto &argTI = IGF.getTypeInfo(arg->getType());

    // Bitcast indirect argument pointers to the right storage type.
    if (arg->getType().isAddress()) {
      llvm::Value *ptr = params.claimNext();
      ptr = IGF.Builder.CreateBitCast(ptr, IGF.IGM.PtrTy);
      IGF.setLoweredAddress(arg, Address(ptr, argTI.getStorageType(),
                                         argTI.getBestKnownAlignment()));
      continue;
    }

    auto &loadableArgTI = cast<LoadableTypeInfo>(argTI);

    Explosion argExplosion;
    emitForeignParameter(IGF, params, foreignInfo, argTyIdx, arg->getType(),
                         loadableArgTI, argExplosion, false);
    IGF.setLoweredExplosion(arg, argExplosion);
  }

  assert(params.empty() && "didn't claim all parameters!");

  // emitPolymorphicParameters() may create function calls, so we need
  // to initialize the debug location here.
  ArtificialLocation Loc(IGF.getDebugScope(), IGF.IGM.DebugInfo.get(),
                         IGF.Builder);

  // Bind polymorphic arguments. This can only be done after binding
  // all the value parameters, and must be done even for non-polymorphic
  // functions because of imported Objective-C generics.
  emitPolymorphicParameters(
      IGF, *IGF.CurSILFn, *emission, nullptr,
      [&](unsigned paramIndex) -> llvm::Value * {
        SILValue parameter = entry->getArguments()[paramIndex];
        return IGF.getLoweredSingletonExplosion(parameter);
      });
}

/// Get metadata for the dynamic Self type if we have it.
static void emitDynamicSelfMetadata(IRGenSILFunction &IGF) {
  if (!IGF.CurSILFn->hasDynamicSelfMetadata())
    return;

  const SILArgument *selfArg = IGF.CurSILFn->getDynamicSelfMetadata();
  auto selfTy = selfArg->getType().getASTType();
  CanMetatypeType metaTy =
    dyn_cast<MetatypeType>(selfTy);
  IRGenFunction::DynamicSelfKind selfKind;
  if (!metaTy)
    selfKind = IRGenFunction::ObjectReference;
  else {
    selfTy = metaTy.getInstanceType();
    switch (metaTy->getRepresentation()) {
    case MetatypeRepresentation::Thin:
      assert(selfTy.isForeignReferenceType() &&
             "Only foreign reference metatypes are allowed to be thin");
      selfKind = IRGenFunction::ObjectReference;
      break;
    case MetatypeRepresentation::Thick:
      selfKind = IRGenFunction::SwiftMetatype;
      break;
    case MetatypeRepresentation::ObjC:
      selfKind = IRGenFunction::ObjCMetatype;
      break;
    }
  }
  llvm::Value *value = IGF.getLoweredExplosion(selfArg).claimNext();
  if (auto dynSelfTy = dyn_cast<DynamicSelfType>(selfTy))
    selfTy = dynSelfTy.getSelfType();

  // Specify the exact Self type if we know it, either because the class
  // is final, or because the function we're emitting is a method with the
  // [exact_self_class] attribute set on it during the SIL pipeline.
  bool isExact = selfTy->getClassDecl()->isFinal()
    || IGF.CurSILFn->isExactSelfClass();

  IGF.setDynamicSelfMetadata(selfTy, isExact, value, selfKind);
}

/// C++ interop might refer to the type metadata in some scenarios.
/// This function covers those cases and makes sure metadata is emitted
/// for the foreign types.
static void noteUseOfMetadataByCXXInterop(IRGenerator &IRGen,
                                          const SILFunction *f,
                                          const TypeExpansionContext &context) {
  auto type = f->getLoweredFunctionType();

  // Notes the use of foreign types in generic arguments for C++ interop.
  auto processType = [&](CanType type) {
    struct Walker : TypeWalker {
      Walker(IRGenerator &IRGen) : IRGen(IRGen) {}

      Action walkToTypePre(Type ty) override {
        if (auto *nominal = ty->getAs<NominalType>()) {
          if (nominal->hasGenericArgs())
            genericDepth++;
          else
            noteUseOfTypeMetadata(nominal->getDecl());
        }
        return Action::Continue;
      }

      Action walkToTypePost(Type ty) override {
        if (auto *nominal = ty->getAs<NominalType>())
          if (nominal->hasGenericArgs())
            genericDepth--;

        return Action::Continue;
      }

      void noteUseOfTypeMetadata(NominalTypeDecl *type) {
        if (genericDepth == 0)
          return;
        if (!IRGen.hasLazyMetadata(type) || !type->hasClangNode())
          return;
        IRGen.noteUseOfTypeMetadata(type);
      }
      IRGenerator &IRGen;
      int genericDepth = 0;
    } walker{IRGen};
    type.walk(walker);
  };

  for (const auto &param : type->getParameters())
    processType(param.getArgumentType(IRGen.SIL, type, context));
  for (const auto &result : type->getResultsWithError())
    processType(result.getReturnValueType(IRGen.SIL, type, context));
}

/// If \p f implements a C++ virtual method, emit the class's vtable (for a key
/// function) and the method's adjusting thunks.
static void emitCxxVirtualMethodTables(IRGenModule &IGM, SILFunction *f) {
  SILDeclRef declRef = f->getDeclRef();
  if (declRef.isNull() || !declRef.hasDecl() ||
      !declRef.getDecl()->getAttrs().hasAttribute<CxxDeclAttr>())
    return;

  const Decl *interface = declRef.getDecl()->getImplementedObjCDecl();
  if (!interface)
    return;
  if (auto *thunk = dyn_cast<FuncDecl>(interface))
    if (auto *original =
            IGM.Context.getClangModuleLoader()->getOriginalForVirtualThunk(
                thunk))
      interface = original;

  auto *method =
      dyn_cast_or_null<clang::CXXMethodDecl>(interface->getClangDecl());
  if (method && method->isVirtual())
    clang::CodeGen::emitVirtualMethodTables(IGM.getClangCGM(), method);
}

/// Emit the definition for the given SIL constant.
void IRGenModule::emitSILFunction(SILFunction *f) {
  if (f->isExternalDeclaration())
    return;

  // Do not emit bodies of public_external or package_external functions.
  if (hasPublicOrPackageVisibility(f->getLinkage(),
                                   f->getASTContext().SILOpts.EnableSerializePackage) &&
      f->isAvailableExternally())
    return;

  // Type metadata for foreign references is not yet supported on Windows. Bug #76168.
  if (Context.LangOpts.EnableCXXInterop && !Context.LangOpts.hasFeature(Feature::Embedded) &&
      f->getLinkage() == SILLinkage::Public &&
      !Context.LangOpts.Target.isOSWindows())
    noteUseOfMetadataByCXXInterop(IRGen, f, TypeExpansionContext(*f));

  PrettyStackTraceSILFunction stackTrace("emitting IR", f);

  // Get the LLVM function we will emit. If it has already been defined, error.
  auto llvmF = getAddrOfSILFunction(f, ForDefinition,
                                    f->isDynamicallyReplaceable());
  if (!llvmF->empty()) {
    auto &diags = Context.Diags;
    diags.diagnose(f->getLocation().getSourceLoc(), diag::ir_function_redefinition_external, llvmF->getName());
    return;
  }

  // Mark as llvm.used if @used.
  if (f->markedAsUsed())
    addUsedGlobal(llvmF);

  IRGenSILFunction(*this, f, llvmF).emitSILFunction();

  emitCxxVirtualMethodTables(*this, f);
}

void IRGenSILFunction::emitSILFunction() {
  LLVM_DEBUG(llvm::dbgs() << "emitting SIL function: ";
             CurSILFn->printName(llvm::dbgs());
             llvm::dbgs() << '\n';
             CurSILFn->print(llvm::dbgs()));

  assert(!CurSILFn->empty() && "function has no basic blocks?!");

  if (CurSILFn->getDynamicallyReplacedFunction())
    IGM.IRGen.addDynamicReplacement(CurSILFn);

  if (CurSILFn->getLinkage() == SILLinkage::Shared) {
    if (CurSILFn->isAlwaysEmitIntoClient() &&
        CurSILFn->hasOpaqueResultTypeWithAvailabilityConditions()) {
      auto *V = CurSILFn->getLocation().castToASTNode<ValueDecl>();
      auto *opaqueResult = V->getOpaqueResultTypeDecl();
      // `@_alwaysEmitIntoClient` declaration with opaque result
      // has to emit opaque type descriptor into client module
      // when it has availability conditions because the underlying
      // type in such cases is unknown until runtime.
      IGM.maybeEmitOpaqueTypeDecl(opaqueResult);
    }
  }

  auto funcTy = CurSILFn->getLoweredFunctionType();
  bool isAsyncFn = funcTy->isAsync();
  if (isAsyncFn && funcTy->getLanguage() == SILFunctionLanguage::Swift) {
    emitAsyncFunctionPointer(IGM,
                             CurFn,
                             LinkEntity::forSILFunction(CurSILFn),
                             getAsyncContextLayout(*this).getSize());

    if (IGM.getOptions().EmitAsyncFramePushPopMetadata &&
        IGM.TargetInfo.OutputObjectFormat  == llvm::Triple::MachO) {
      CurFn->addFnAttr("async_entry");
      CurFn->addFnAttr(llvm::Attribute::NoInline);
    }

    // For debugging purposes we always want a frame that stores the async
    // context.
    if (IGM.getOptions().AsyncFramePointerAll)
      CurFn->addFnAttr("frame-pointer", "all");
  }
  if (isAsyncFn) {
    IGM.noteSwiftAsyncFunctionDef();
  }
  if (funcTy->isCalleeAllocatedCoroutine()) {
    emitCoroFunctionPointer(IGM, CurFn, LinkEntity::forSILFunction(CurSILFn));
  }

  if (CurSILFn->isRuntimeAccessible())
    IGM.addAccessibleFunction(
        AccessibleFunction::forSILFunction(IGM, CurSILFn));

  // Emit distributed accessor, and mark the thunk as accessible
  // by name at runtime through it.
  if (CurSILFn->isDistributed() && CurSILFn->isThunk() == IsThunk) {
    IGM.emitDistributedTargetAccessor(CurSILFn);
  }

  // Configure the dominance resolver.
  // TODO: consider re-using a dom analysis from the PassManager
  // TODO: consider using a cheaper analysis at -O0
  setDominanceResolver([](IRGenFunction &IGF_,
                          DominancePoint activePoint,
                          DominancePoint dominatingPoint) -> bool {
    IRGenSILFunction &IGF = static_cast<IRGenSILFunction&>(IGF_);
    if (!IGF.Dominance) {
      IGF.Dominance.reset(new DominanceInfo(IGF.CurSILFn));
    }
    return IGF.Dominance->dominates(dominatingPoint.as<SILBasicBlock>(),
                                    activePoint.as<SILBasicBlock>());
  });

  if (IGM.DebugInfo)
    IGM.DebugInfo->emitFunction(*CurSILFn, CurFn);

  if (!CurSILFn->useStackForPackMetadata())
    packMetadataStackPromotionDisabled = true;

  // Map the entry bb.
  LoweredBBs[&*CurSILFn->begin()] = LoweredBB(&CurFn->back(), {});
  // Create LLVM basic blocks for the other bbs.
  for (auto bi = std::next(CurSILFn->begin()), be = CurSILFn->end(); bi != be;
       ++bi) {
    // FIXME: Use the SIL basic block's name.
    llvm::BasicBlock *llBB = llvm::BasicBlock::Create(IGM.getLLVMContext());
    auto phis = emitPHINodesForBBArgs(*this, &*bi, llBB);
    CurFn->insert(CurFn->end(), llBB);
    LoweredBBs[&*bi] = LoweredBB(llBB, std::move(phis));
  }

  auto entry = LoweredBBs.begin();
  Builder.SetInsertPoint(entry->second.bb);

  // Map the LLVM arguments to arguments on the entry point BB.
  Explosion params = collectParameters();

  switch (funcTy->getLanguage()) {
  case SILFunctionLanguage::Swift:
    emitEntryPointArgumentsNativeCC(*this, entry->first, params);
    break;
  case SILFunctionLanguage::C:
    emitEntryPointArgumentsCOrObjC(*this, entry->first, params, funcTy);
    break;
  }
  emitDynamicSelfMetadata(*this);

  assert(params.empty() && "did not map all llvm params to SIL params?!");

#ifndef NDEBUG
  for (auto &BB : *CurSILFn) {
    for (auto &I : BB) {
      if (auto *DPMI = dyn_cast<DeallocPackMetadataInst>(&I)) {
        DynamicMetadataPackDeallocs[DPMI->getIntroducer()].push_back(DPMI);
        continue;
      }
      if (auto *DSI = dyn_cast<DeallocStackInst>(&I)) {
        auto *I = DSI->getOperand()->getDefiningInstruction();
        if (!I)
          continue;
        auto *PAI = dyn_cast<PartialApplyInst>(I);
        if (!PAI || !PAI->isOnStack())
          continue;
        DynamicMetadataPackDeallocs[PAI].push_back(DSI);
      }
    }
  }
#endif

  // It's really nice to be able to assume that we've already emitted
  // all the values from dominating blocks --- it makes simple
  // peepholing more powerful and allows us to avoid the need for
  // nasty "forward-declared" values.  We can do this by emitting
  // blocks using a simple walk through the successor graph.
  //
  // We do want to preserve the original source order, but that's done
  // by having previously added all the primary blocks to the LLVM
  // function in their original order.  As long as any secondary
  // blocks are inserted after the current IP instead of at the end
  // of the function, we're fine.

  // Invariant: for every block in the work queue, we have visited all
  // of its dominators.
  // Start with the entry block, for which the invariant trivially holds.
  BasicBlockWorklist workQueue(&*CurSILFn->getEntryBlock());

  while (SILBasicBlock *bb = workQueue.pop()) {
    // Emit the block.
    visitSILBasicBlock(bb);

#ifndef NDEBUG
    // Assert that the current IR IP (if valid) is immediately prior
    // to the initial IR block for the next primary SIL block.
    // It's not semantically necessary to preserve SIL block order,
    // but we really should.
    if (auto curBB = Builder.GetInsertBlock()) {
      auto next = std::next(SILFunction::iterator(bb));
      if (next != CurSILFn->end()) {
        auto nextBB = LoweredBBs[&*next].bb;
        assert(&*std::next(curBB->getIterator()) == nextBB &&
               "lost source SIL order?");
      }
    }
#endif

    // The immediate dominator of a successor of this block needn't be
    // this block, but it has to be something which dominates this
    // block.  In either case, we've visited it.
    //
    // Therefore the invariant holds of all the successors, and we can
    // queue them up if we haven't already visited them.
    for (auto *succBB : bb->getSuccessorBlocks()) {
      workQueue.pushIfNotVisited(succBB);
    }
  }

  // If there are dead blocks in the SIL function, we might have left
  // invalid blocks in the IR.  Do another pass and kill them off.
  for (SILBasicBlock &bb : *CurSILFn)
    if (!workQueue.isVisited(&bb))
      LoweredBBs[&bb].bb->eraseFromParent();

}

void IRGenSILFunction::estimateStackSize() {
  if (EstimatedStackSize >= 0)
    return;

  // TODO: as soon as we generate alloca instructions with accurate lifetimes
  // we should also do a better stack size calculation here. Currently we
  // add all stack sizes even if life ranges do not overlap.
  for (SILBasicBlock &BB : *CurSILFn) {
    for (SILInstruction &I : BB) {
      if (auto *ASI = dyn_cast<AllocStackInst>(&I)) {
        const TypeInfo &type = getTypeInfo(ASI->getElementType());
        if (llvm::Constant *SizeConst = type.getStaticSize(IGM)) {
          auto *SizeInt = cast<llvm::ConstantInt>(SizeConst);
          EstimatedStackSize += (int)SizeInt->getSExtValue();
        }
      }
    }
  }
}

void IRGenSILFunction::setupDebugLocationFor(SILInstruction &I,
                                             const bool IsInCleanupBlock) {
  // Choose the debug location to use when lowering `I`.
  // If `I` contains a non CleanupLocation location, use that location.
  //
  // CleanupLocations point to the declaration of the object being destroyed
  // (for diagnostic purposes); using it would create jumps in the line table.
  // The jumps are avoided by:
  // * If `I` has a cleanup location but is followed by non-cleanup locations,
  // keep the location used in the previous instruction.
  // * Otherwise (all subsequent instructions have CleanupLocations), use the
  // location at the end of the BB, which matches the end-of-scope location.
  const SILDebugScope *DS = I.getDebugScope();
  SILLocation ILoc = I.getLoc();
  const bool IsCleanupInstruction = ILoc.is<CleanupLocation>();

  if (!IsInCleanupBlock && IsCleanupInstruction) {
    // Reuse the last location, unless there is none.
    if (Builder.getCurrentDebugLocation() == llvm::DebugLoc())
      IGM.DebugInfo->setCurrentLoc(Builder, DS,
                                   RegularLocation::getAutoGeneratedLocation());
    return;
  }

  if (IsInCleanupBlock) {
    auto *BB = I.getParent();
    assert(BB->getTerminator());
    ILoc = BB->getTerminator()->getLoc();
    DS = BB->getTerminator()->getDebugScope();
  }

  if (DS)
    IGM.DebugInfo->setCurrentLoc(Builder, DS, ILoc);
}

/// Find the first instruction `I` such that `I` and all subsequent instructions
/// in `BB` have a CleanupLocation (or are a TerminatorInst). The terminator
/// instruction is always included.
static SILInstruction *findFirstCleanupBlockInstruction(SILBasicBlock &BB) {
  SILInstruction *I = BB.getTerminator();
  for (SILInstruction *Prev = I->getPreviousInstruction(); Prev;
       Prev = Prev->getPreviousInstruction()) {
    if (!Prev->getLoc().is<CleanupLocation>())
      return I;
    I = Prev;
  }
  return I;
}

void IRGenSILFunction::visitSILBasicBlock(SILBasicBlock *BB) {
  // Insert into the lowered basic block.
  llvm::BasicBlock *llBB = getLoweredBB(BB).bb;
  Builder.SetInsertPoint(llBB);
  // Blocks are not emitted in control flow order; the current location may
  // come from an unrelated block.
  if (IGM.DebugInfo)
    IGM.DebugInfo->clearLoc(Builder);

  bool InEntryBlock = BB->pred_empty();

  // Set this block as the dominance point.  This implicitly communicates
  // with the dominance resolver configured in emitSILFunction.
  DominanceScope dominance(*this, InEntryBlock ? DominancePoint::universal()
                                               : DominancePoint(BB));

  SILInstruction *const CleanupBlockStartInst =
      findFirstCleanupBlockInstruction(*BB);
  bool IsInCleanupBlock = false;

  for (auto &I : *BB) {
    IsInCleanupBlock = (&I == CleanupBlockStartInst);

    if (IGM.DebugInfo) {
      setupDebugLocationFor(I, IsInCleanupBlock);
      if (isa<TermInst>(&I))
        emitDebugVariableRangeExtension(BB);
    }

#ifdef CHECK_RUNTIME_EFFECT_ANALYSIS
    IGM.effectOfRuntimeFuncs = RuntimeEffect::NoEffect;
    IGM.emittedRuntimeFuncs.clear();
#endif

    assert(OutstandingStackPackAllocs.empty());

    visit(&I);

#ifndef NDEBUG
    if (!OutstandingStackPackAllocs.empty()) {
      auto iter = DynamicMetadataPackDeallocs.find(&I);
      if ((iter == DynamicMetadataPackDeallocs.end() ||
           iter->getSecond().size() == 0) &&
          !getDeadEndBlocks()->isDeadEnd(I.getParent())) {
        llvm::errs()
            << "Instruction missing on-stack pack metadata cleanups!\n";
        I.print(llvm::errs());
        llvm::errs() << "\n In function:\n";
        CurSILFn->print(llvm::errs());
        llvm::errs() << "Allocated the following on-stack pack metadata:\n";
        for (auto pair : OutstandingStackPackAllocs) {
          StackAddress addr;
          llvm::Value *shape;
          uint8_t kind;
          std::tie(addr, shape, kind) = pair;
          switch ((GenericRequirement::Kind)kind) {
          case GenericRequirement::Kind::MetadataPack:
            llvm::errs() << "- Metadata Pack: ";
            break;
          case GenericRequirement::Kind::WitnessTablePack:
            llvm::errs() << "- Witness Table Pack: ";
            break;
          default:
            llvm_unreachable("bad requirement in stack pack alloc");
          }
          addr.getAddressPointer()->print(llvm::errs());
          llvm::errs() << "\n";
        }
        CurFn->print(llvm::errs());
        llvm::report_fatal_error(
            "Instruction resulted in on-stack pack metadata emission but no "
            "cleanup instructions were added");
        // The markers which indicate where on-stack pack metadata should be
        // deallocated were not inserted for I.  To fix this, add I's opcode to
        // SILInstruction::mayRequirePackMetadata subject to the appropriate
        // checks.
      }
    }
#endif
    // Record the on-stack pack allocations emitted on behalf of this SIL
    // instruction.  They will be cleaned up when visiting the corresponding
    // cleanup markers.
    for (auto pair : OutstandingStackPackAllocs) {
      StackPackAllocs[&I].push_back(pair);
    }
    OutstandingStackPackAllocs.clear();

#ifdef CHECK_RUNTIME_EFFECT_ANALYSIS
    if (!isa<DebugValueInst>(&I)) {
      SILType impactType;
      RuntimeEffect silImpact = getRuntimeEffect(&I, impactType);
      if ((unsigned)IGM.effectOfRuntimeFuncs & ~(unsigned)silImpact) {
        llvm::errs() << "Missing runtime impact " << (unsigned)silImpact
                     << ", expected: " << (unsigned)IGM.effectOfRuntimeFuncs
                     << "\n in " << I
                     << "emitted runtime functions:\n";
        for (const char *funcName : IGM.emittedRuntimeFuncs) {
          llvm::errs() << "  " << funcName << "()\n";
        }
        llvm_unreachable("wrong runtime impact definition");
      }
    }
#endif
  }

  assert(Builder.hasPostTerminatorIP() && "SIL bb did not terminate block?!");
}

void IRGenSILFunction::visitDifferentiableFunctionInst(
    DifferentiableFunctionInst *i) {
  auto origFn = i->getOriginalFunction();
  auto origFnType =
      i->getOriginalFunction()->getType().castTo<SILFunctionType>();
  auto origFnExp = getLoweredExplosion(origFn);
  if (origFnType->isDifferentiable()) {
    setLoweredExplosion(i, origFnExp);
    return;
  }

  Explosion e;
  e.add(origFnExp.claimAll());
  // TODO(TF-1211): Uncomment assertions after upstreaming differentiation
  // transform.
  // The mandatory differentiation transform canonicalizes
  // `differentiable_function` instructions and ensures that derivative operands
  // are populated.
  /*
  assert(i->hasDerivativeFunctions());
  for (auto &derivFnOperand : i->getDerivativeFunctionArray())
    e.add(getLoweredExplosion(derivFnOperand.get()).claimAll());
  setLoweredExplosion(i, e);
  */
  // Note: code below is a temporary measure until TF-1211. Derivative function
  // operands should always exist after the differentiation transform.
  auto getDerivativeExplosion = [&](AutoDiffDerivativeFunctionKind kind) {
    // If the derivative value exists, get its explosion.
    if (i->hasDerivativeFunctions())
      return getLoweredExplosion(i->getDerivativeFunction(kind));
    // Otherwise, create an undef explosion.
    auto derivativeFnType = origFnType->getAutoDiffDerivativeFunctionType(
        i->getParameterIndices(), i->getResultIndices(), kind,
        i->getModule().Types,
        LookUpConformanceInModule());
    auto *undef = SILUndef::get(
        i->getFunction(), SILType::getPrimitiveObjectType(derivativeFnType));
    return getLoweredExplosion(undef);
  };
  auto jvpExp = getDerivativeExplosion(AutoDiffDerivativeFunctionKind::JVP);
  e.add(jvpExp.claimAll());
  auto vjpExp = getDerivativeExplosion(AutoDiffDerivativeFunctionKind::VJP);
  e.add(vjpExp.claimAll());
  setLoweredExplosion(i, e);
}

void IRGenSILFunction::
visitLinearFunctionInst(LinearFunctionInst *i) {
  auto origExp = getLoweredExplosion(i->getOriginalFunction());
  Explosion e;
  e.add(origExp.claimAll());
  assert(i->hasTransposeFunction());
  e.add(getLoweredExplosion(i->getTransposeFunction()).claimAll());
  setLoweredExplosion(i, e);
}

void IRGenSILFunction::visitDifferentiableFunctionExtractInst(
    DifferentiableFunctionExtractInst *i) {
  unsigned structFieldOffset = i->getExtractee().rawValue;
  unsigned fieldSize = 1;
  auto fnRepr = i->getOperand()->getType().getFunctionRepresentation();
  if (fnRepr == SILFunctionTypeRepresentation::Thick) {
    structFieldOffset *= 2;
    fieldSize = 2;
  }
  auto diffFnExp = getLoweredExplosion(i->getOperand());
  assert(diffFnExp.size() == fieldSize * 3);
  Explosion e;
  e.add(diffFnExp.getRange(structFieldOffset, structFieldOffset + fieldSize));
  (void)diffFnExp.claimAll();
  setLoweredExplosion(i, e);
}

void IRGenSILFunction::
visitLinearFunctionExtractInst(LinearFunctionExtractInst *i) {
  unsigned structFieldOffset = i->getExtractee().rawValue;
  unsigned fieldSize = 1;
  auto fnRepr = i->getOperand()->getType().getFunctionRepresentation();
  if (fnRepr == SILFunctionTypeRepresentation::Thick) {
    structFieldOffset *= 2;
    fieldSize = 2;
  }
  auto diffFnExp = getLoweredExplosion(i->getOperand());
  assert(diffFnExp.size() == fieldSize * 2);
  Explosion e;
  e.add(diffFnExp.getRange(structFieldOffset, structFieldOffset + fieldSize));
  (void)diffFnExp.claimAll();
  setLoweredExplosion(i, e);
}

void IRGenSILFunction::visitDifferentiabilityWitnessFunctionInst(
    DifferentiabilityWitnessFunctionInst *i) {
  llvm::Value *diffWitness =
      IGM.getAddrOfDifferentiabilityWitness(i->getWitness());
  unsigned offset = 0;
  switch (i->getWitnessKind()) {
  case DifferentiabilityWitnessFunctionKind::JVP:
    offset = 0;
    break;
  case DifferentiabilityWitnessFunctionKind::VJP:
    offset = 1;
    break;
  case DifferentiabilityWitnessFunctionKind::Transpose:
    llvm_unreachable("Not yet implemented");
  }

  diffWitness = Builder.CreateStructGEP(IGM.DifferentiabilityWitnessTy,
                                        diffWitness, offset);
  diffWitness = Builder.CreateLoad(
      Address(diffWitness, IGM.Int8PtrTy, IGM.getPointerAlignment()));

  auto fnType = cast<SILFunctionType>(i->getType().getASTType());
  Signature signature = IGM.getSignature(fnType);
  diffWitness = Builder.CreateBitCast(diffWitness, IGM.PtrTy);

  setLoweredFunctionPointer(
      i, FunctionPointer::createUnsigned(fnType, diffWitness, signature, true));
}

void IRGenSILFunction::visitHasSymbolInst(HasSymbolInst *i) {
  auto fn = IGM.emitHasSymbolFunction(i->getDecl());
  llvm::CallInst *call = Builder.CreateCall(fn->getFunctionType(), fn, {});

  Explosion e;
  e.add(call);
  setLoweredValue(i, e);
}

FunctionPointer::Kind irgen::classifyFunctionPointerKind(SILFunction *fn) {
  using SpecialKind = FunctionPointer::SpecialKind;

  // Check for some special cases, which are currently all async:
  if (fn->isAsync()) {
    auto name = fn->getName();
    if (name == "swift_task_future_wait")
      return SpecialKind::TaskFutureWait;
    if (name == "swift_task_future_wait_throwing")
      return SpecialKind::TaskFutureWaitThrowing;

    if (name == "swift_asyncLet_get")
      return SpecialKind::AsyncLetGet;
    if (name == "swift_asyncLet_get_throwing")
      return SpecialKind::AsyncLetGetThrowing;

    if (name == "swift_asyncLet_finish")
      return SpecialKind::AsyncLetFinish;

    if (name == "swift_taskGroup_wait_next_throwing")
      return SpecialKind::TaskGroupWaitNext;

    if (name == "swift_taskGroup_waitAll")
      return SpecialKind::TaskGroupWaitAll;

    if (name == "swift_distributed_execute_target" ||
        name == "swift_distributed_execute_target_with_isolation")
      return SpecialKind::DistributedExecuteTarget;
  }

  if (isKeyPathAccessorRepresentation(fn->getRepresentation())) {
    return SpecialKind::KeyPathAccessor;
  }

  if (fn->isCalleeAllocatedCoroutine()) {
    return FunctionPointer::Kind::CoroFunctionPointer;
  }

  return fn->getLoweredFunctionType();
}
// Async functions that end up with weak_odr or linkonce_odr linkage may not be
// directly called because we need to preserve the connection between the
// function's implementation and the function's context size in the async
// function pointer data structure.
static bool mayDirectlyCallAsync(SILFunction *fn) {
  switch (fn->getLinkage()) {
  case SILLinkage::PublicNonABI:
  case SILLinkage::PackageNonABI:
  case SILLinkage::Shared:
    return false;
  case SILLinkage::Public:
  case SILLinkage::Package:
  case SILLinkage::Hidden:
  case SILLinkage::Private:
  case SILLinkage::PublicExternal:
  case SILLinkage::PackageExternal:
  case SILLinkage::HiddenExternal:
    return true;
  }
  llvm_unreachable("Invalid SIL linkage");
}

void IRGenSILFunction::visitFunctionRefBaseInst(FunctionRefBaseInst *i) {
  auto fn = i->getInitiallyReferencedFunction();
  PrettyStackTraceSILFunction entry("lowering reference to", fn);

  auto fnType = fn->getLoweredFunctionType();

  auto fpKind = irgen::classifyFunctionPointerKind(fn);
  const clang::CXXConstructorDecl *cxxCtorDecl = nullptr;

  if (auto *clangFnDecl = fn->getClangDecl())
    cxxCtorDecl = dyn_cast<clang::CXXConstructorDecl>(clangFnDecl);

  auto sig =
      IGM.getSignature(fnType, fpKind, true /*forStaticCall*/, cxxCtorDecl);

  // Note that the pointer value returned by getAddrOfSILFunction doesn't
  // necessarily have element type sig.getType(), e.g. if it's imported.
  // FIXME: should we also be using this for dynamic async functions?
  // We seem to completely ignore this in the standard async FP path below.
  auto *fnPtr = IGM.getAddrOfSILFunction(
      fn, NotForDefinition, false /*isDynamicallyReplaceableImplementation*/,
      isa<PreviousDynamicFunctionRefInst>(i));

  // For ordinary async functions, produce both the async FP and the
  // direct address of the function.  In the common case where we
  // directly call the function, we'll want to call the latter rather
  // than indirecting through the async FP.
  llvm::Constant *value;
  llvm::Constant *secondaryValue;
  bool useSignature = false;
  if (fpKind.isAsyncFunctionPointer()) {
    value = IGM.getAddrOfAsyncFunctionPointer(fn);
    value = llvm::ConstantExpr::getBitCast(value, fnPtr->getType());
    secondaryValue = mayDirectlyCallAsync(fn) ?
      IGM.getAddrOfSILFunction(fn, NotForDefinition) : nullptr;
    if (!secondaryValue)
      useSignature = true;

  } else if (fpKind.isCoroFunctionPointer()) {
    value = IGM.getAddrOfCoroFunctionPointer(fn);
    value = llvm::ConstantExpr::getBitCast(value, fnPtr->getType());
    secondaryValue = mayDirectlyCallAsync(fn)
                         ? IGM.getAddrOfSILFunction(fn, NotForDefinition)
                         : nullptr;
    if (!secondaryValue)
      useSignature = true;

    // For ordinary sync functions and special async functions, produce
    // only the direct address of the function.  The runtime does not
    // define async FP symbols for the special async functions it defines.
  } else {
    value = fnPtr;
    secondaryValue = nullptr;
  }
  // For ObjC direct methods with precondition thunks enabled, resolve to
  // the thunk instead of the true implementation. The thunk performs nil
  // receiver checks (and class realization for class methods) before
  // tail-calling the implementation.
  if (auto *clangDecl = fn->getClangDecl()) {
    if (auto *objcMethodDecl = dyn_cast<clang::ObjCMethodDecl>(clangDecl)) {
      swift::ClangImporter *CI =
          static_cast<ClangImporter *>(IGM.Context.getClangModuleLoader());
      if (objcMethodDecl->isDirectMethod() &&
          CI->getCodeGenOpts().ObjCDirectPreconditionThunk) {
        const auto *cd = objcMethodDecl->getClassInterface();
        bool receiverCanBeNull = true;
        bool classObjectCanBeUnrealized = objcMethodDecl->isClassMethod();
        llvm::Function *thunkFn =
            clang::CodeGen::getObjCDirectMethodCallee(
                IGM.getClangCGM(), objcMethodDecl, cd, receiverCanBeNull,
                classObjectCanBeUnrealized);
        value = thunkFn;
      }
    }
  }

  FunctionPointer fp =
      FunctionPointer::forDirect(fpKind, value, secondaryValue, sig, useSignature);
  // Update the foreign no-throw information if needed.
  if (auto *cd = fn->getClangDecl()) {
    if (auto *cfd = dyn_cast<clang::FunctionDecl>(cd)) {
      if (IGM.isCxxNoThrow(const_cast<clang::FunctionDecl *>(cfd)))
        fp.setForeignNoThrow();
    }
    if (IGM.emittedForeignFunctionThunksWithExceptionTraps.count(fnPtr))
      fp.setForeignCallCatchesExceptionInThunk();
  }
  // Store the function as a FunctionPointer so we can avoid bitcasting
  // or thunking if we don't need to.
  setLoweredFunctionPointer(i, fp);
}

void IRGenSILFunction::visitFunctionRefInst(FunctionRefInst *i) {
  visitFunctionRefBaseInst(i);
}

void IRGenSILFunction::visitDynamicFunctionRefInst(DynamicFunctionRefInst *i) {
  visitFunctionRefBaseInst(i);
}

void IRGenSILFunction::visitPreviousDynamicFunctionRefInst(
    PreviousDynamicFunctionRefInst *i) {
  if (UseBasicDynamicReplacement) {
    IGM.unimplemented(i->getLoc().getSourceLoc(),
      ": calling the original implementation of a dynamic function is not "
      "supported with -Xllvm -basic-dynamic-replacement");
  }
  visitFunctionRefBaseInst(i);
}

void IRGenSILFunction::visitAllocGlobalInst(AllocGlobalInst *i) {
  SILGlobalVariable *var = i->getReferencedGlobal();
  SILType loweredTy = var->getLoweredType();
  auto &ti = getTypeInfo(loweredTy);

  auto expansion = IGM.getResilienceExpansionForLayout(var);

  // If the global is fixed-size in all resilience domains that can see it,
  // we allocated storage for it statically, and there's nothing to do.
  if (ti.isFixedSize(expansion))
    return;

  // Otherwise, the static storage for the global consists of a fixed-size
  // buffer.
  Address addr = IGM.getAddrOfSILGlobalVariable(var, ti,
                                                NotForDefinition);
  emitAllocateValueInBuffer(*this, loweredTy, addr);
}

void IRGenSILFunction::visitGlobalAddrInst(GlobalAddrInst *i) {
  SILGlobalVariable *var = i->getReferencedGlobal();
  SILType loweredTy = var->getLoweredType();
  auto &ti = getTypeInfo(loweredTy);

  auto expansion = IGM.getResilienceExpansionForLayout(var);

  // If the variable is empty in all resilience domains that can see it,
  // don't actually emit a symbol for the global at all, just return undef.
  if (ti.isKnownEmpty(expansion)) {
    setLoweredAddress(i, ti.getUndefAddress());
    return;
  }

  Address addr = IGM.getAddrOfSILGlobalVariable(var, ti,
                                                NotForDefinition);

  // Get the address of the type in context.
  auto getAddressInContext = [this, &var](auto addr) -> Address {
    SILType loweredTyInContext =
        var->getLoweredTypeInContext(getExpansionContext());
    auto &tiInContext = getTypeInfo(loweredTyInContext);
    auto ptr = Builder.CreateBitOrPointerCast(addr.getAddress(), IGM.PtrTy);
    addr = Address(ptr, tiInContext.getStorageType(),
                   tiInContext.getBestKnownAlignment());
    return addr;
  };

  // If the global is fixed-size in all resilience domains that can see it,
  // we allocated storage for it statically, and there's nothing to do.
  if (ti.isFixedSize(expansion)) {
    addr = getAddressInContext(addr);
    setLoweredAddress(i, addr);
    return;
  }

  // Otherwise, the static storage for the global consists of a fixed-size
  // buffer; project it.
  addr = emitProjectValueInBuffer(*this, loweredTy, addr);
  addr = getAddressInContext(addr);
  setLoweredAddress(i, addr);
}

void IRGenSILFunction::visitGlobalValueInst(GlobalValueInst *i) {
  SILGlobalVariable *var = i->getReferencedGlobal();
  assert(var->isInitializedObject() &&
         "global_value only supported for statically initialized objects");
  SILType loweredTy = var->getLoweredType();
  assert(loweredTy == i->getType());
  auto &ti = getTypeInfo(loweredTy);
  assert(ti.isFixedSize(IGM.getResilienceExpansionForLayout(var)));

  llvm::Value *Ref = IGM.getAddrOfSILGlobalVariable(var, ti,
                                                NotForDefinition).getAddress();
  // We don't need to initialize the global object if it's never used for
  // something which can access the object header.
  if (!i->isBare() && !IGM.canMakeStaticObjectReadOnly(var->getLoweredType())) {
    auto ClassType = loweredTy.getASTType();
    llvm::Value *Metadata =
      emitClassHeapMetadataRef(*this, ClassType, MetadataValueType::TypeMetadata,
                               MetadataState::Complete);
    llvm::Value *CastAddr = Builder.CreateBitCast(Ref, IGM.RefCountedPtrTy);
    llvm::Value *InitRef = emitInitStaticObjectCall(Metadata, CastAddr, "staticref");
    Ref = Builder.CreateBitCast(InitRef, Ref->getType());
  }
  Explosion e;
  e.add(Ref);
  setLoweredExplosion(i, e);
}

void IRGenSILFunction::visitBaseAddrForOffsetInst(BaseAddrForOffsetInst *i) {
  auto storageTy = IGM.getStorageType(i->getType());
  llvm::Value *addr = llvm::ConstantPointerNull::get(IGM.PtrTy);
  setLoweredAddress(i, Address(addr, storageTy, Alignment()));
}

void IRGenSILFunction::visitMetatypeInst(swift::MetatypeInst *i) {
  auto metaTy = i->getType().castTo<MetatypeType>();
  Explosion e;
  emitMetatypeRef(*this, metaTy, e);
  setLoweredExplosion(i, e);
}

static llvm::Value *getClassBaseValue(IRGenSILFunction &IGF,
                                      SILValue v) {
  if (v->getType().isAddress()) {
    auto addr = IGF.getLoweredAddress(v);
    return IGF.Builder.CreateLoad(addr);
  }

  Explosion e = IGF.getLoweredExplosion(v);
  return e.claimNext();
}

void IRGenSILFunction::visitValueMetatypeInst(swift::ValueMetatypeInst *i) {
  SILType instanceTy = i->getOperand()->getType();
  auto metaTy = i->getType().castTo<MetatypeType>();

  if (metaTy->getRepresentation() == MetatypeRepresentation::Thin) {
    Explosion empty;
    setLoweredExplosion(i, empty);
    return;
  }

  Explosion e;

  if (instanceTy.getClassDecl()) {
    e.add(emitDynamicTypeOfHeapObject(*this,
                           getClassBaseValue(*this, i->getOperand()),
                           metaTy->getRepresentation(), instanceTy));
  } else if (auto arch = instanceTy.getAs<ArchetypeType>()) {
    if (arch->requiresClass()) {
      e.add(emitDynamicTypeOfHeapObject(*this,
                             getClassBaseValue(*this, i->getOperand()),
                             metaTy->getRepresentation(), instanceTy));
    } else {
      Address base = getLoweredAddress(i->getOperand());
      e.add(emitDynamicTypeOfOpaqueArchetype(*this, base,
                                             i->getOperand()->getType()));
      // FIXME: We need to convert this back to an ObjC class for an
      // ObjC metatype representation.
      if (metaTy->getRepresentation() == MetatypeRepresentation::ObjC)
        unimplemented(i->getLoc().getSourceLoc(),
                      "objc metatype of non-class-bounded archetype");
    }
  } else {
    emitMetatypeRef(*this, metaTy, e);
  }

  setLoweredExplosion(i, e);
}

void IRGenSILFunction::visitExistentialMetatypeInst(
                                            swift::ExistentialMetatypeInst *i) {
  Explosion result;
  SILValue op = i->getOperand();
  SILType opType = op->getType();

  switch (opType.getPreferredExistentialRepresentation()) {
  case ExistentialRepresentation::COM: {
    auto *interface = getLoweredSingletonExplosion(op);
    auto *staticType = emitTypeMetadataRef(opType.getASTType());
    auto *dynamicType = Builder.CreateCall(
        IGM.getGetCOMDynamicTypeFunctionPointer(), {interface, staticType});
    result.add(dynamicType);
    break;
  }
  case ExistentialRepresentation::Metatype: {
    Explosion existential = getLoweredExplosion(op);
    emitMetatypeOfMetatype(*this, existential, opType, result);
    break;
  }
  case ExistentialRepresentation::Class: {
    Explosion existential = getLoweredExplosion(op);
    emitMetatypeOfClassExistential(*this, existential, i->getType(),
                                   opType, result);
    break;
  }
  case ExistentialRepresentation::Boxed: {
    Explosion existential = getLoweredExplosion(op);
    emitMetatypeOfBoxedExistential(*this, existential, opType, result);
    break;
  }
  case ExistentialRepresentation::Opaque: {
    Address existential = getLoweredAddress(op);
    emitMetatypeOfOpaqueExistential(*this, existential, opType, result);
    break;
  }
  case ExistentialRepresentation::None:
    llvm_unreachable("Bad existential representation");
  }

  setLoweredExplosion(i, result);
}

static void emitApplyArgument(IRGenSILFunction &IGF, SILValue arg,
                              SILType paramType, Explosion &out,
                              SILInstruction *apply = nullptr, unsigned idx = 0,
                              bool isImplicitIsolatedParameter = false) {
  bool isSubstituted = (arg->getType() != paramType);

  // For indirect arguments, we just need to pass a pointer.
  if (paramType.isAddress()) {
    // This address is of the substituted type.
    auto addr = IGF.getLoweredAddress(arg);

    // If a substitution is in play, just bitcast the address.
    if (isSubstituted) {
      auto origType = IGF.IGM.getStorageType(paramType);
      addr = IGF.Builder.CreateElementBitCast(addr, origType);
    }

    out.add(addr.getAddress());
    return;
  }

  // Otherwise, it's an explosion, which we may need to translate,
  // both in terms of explosion level and substitution levels.
  assert(arg->getType().isObject());

  // Fast path: avoid an unnecessary temporary explosion.
  if (!isSubstituted) {
    bool canForwardLoadToIndirect = false;
    auto *load = dyn_cast<LoadInst>(arg);
    [&]() {
      if (!apply || !load || apply->getParent() != load->getParent())
        return;
      // We cannot forward projections as the code that does the optimization
      // does not know about them.
      if (!isa<AllocStackInst>(load->getOperand()))
        return;
      for (auto it = std::next(load->getIterator()), e = apply->getIterator();
           it != e; ++it) {
        if (isa<LoadInst>(&(*it))) {
          continue;
        }
        return;
      }
      canForwardLoadToIndirect = true;
    }();

    // If we are emitting a parameter for an implicit isolated parameter, then
    // we need to clear the implicit isolated actor bits.
    if (isImplicitIsolatedParameter) {
      auto &loweredValue = IGF.getLoweredValue(arg);
      assert(loweredValue.isExplosionVector() &&
             "Should be an explosion of two pointers");
      auto explosionVector = loweredValue.getKnownExplosionVector();
      assert(explosionVector.size() == 2 && "We should have two values");
      out.add(explosionVector[0]);
      out.add(clearImplicitIsolatedActorBits(IGF, explosionVector[1]));
    } else {
      IGF.getLoweredExplosion(arg, out);
    }
    if (canForwardLoadToIndirect) {
      IGF.setForwardableArgument(idx);
    }
    return;
  }

  Explosion temp = IGF.getLoweredExplosion(arg);
  reemitAsUnsubstituted(IGF, paramType, arg->getType(),
                        temp, out);
}

static llvm::Value *getObjCClassForValue(IRGenFunction &IGF,
                                         llvm::Value *selfValue,
                                         CanAnyMetatypeType selfType) {
  // If we have a Swift metatype, map it to the heap metadata, which
  // will be the Class for an ObjC type.
  switch (selfType->getRepresentation()) {
  case swift::MetatypeRepresentation::ObjC:
    return selfValue;

  case swift::MetatypeRepresentation::Thick:
    // Convert thick metatype to Objective-C metatype.
    return emitClassHeapMetadataRefForMetatype(IGF, selfValue,
                                               selfType.getInstanceType());

  case swift::MetatypeRepresentation::Thin:
    llvm_unreachable("Cannot convert Thin metatype to ObjC metatype");
  }
  llvm_unreachable("bad metatype representation");
}

static llvm::Value *
emitWitnessTableForLoweredCallee(IRGenSILFunction &IGF,
                                 CanSILFunctionType substCalleeType) {
  // This use of getSelfInstanceType() assumes that the instance type is
  // always a meaningful formal type.
  auto substSelfType = substCalleeType->getSelfInstanceType(
      IGF.IGM.getSILModule(), IGF.IGM.getMaximalTypeExpansionContext());
  auto substConformance =
      substCalleeType->getWitnessMethodConformanceOrInvalid();

  llvm::Value *argMetadata = IGF.emitTypeMetadataRef(substSelfType);
  llvm::Value *wtable =
    emitWitnessTableRef(IGF, substSelfType, &argMetadata, substConformance);

  return wtable;
}

Callee LoweredValue::getCallee(IRGenFunction &IGF,
                               llvm::Value *selfValue,
                               CalleeInfo &&calleeInfo) const {
  switch (kind) {
  case Kind::FunctionPointer: {
    auto &fn = getFunctionPointer();
    if (calleeInfo.OrigFnType->getRepresentation() ==
        SILFunctionTypeRepresentation::ObjCMethod) {
      return getObjCDirectMethodCallee(std::move(calleeInfo), fn, selfValue);
    }
    return Callee(std::move(calleeInfo), fn, selfValue);
  }

  case Kind::ObjCMethod: {
    const auto &objcMethod = getObjCMethod();
    assert(selfValue);

    // Convert a metatype 'self' argument to the ObjC class pointer.
    // FIXME: why on earth is this not correctly represented in SIL?
    if (auto metatype = dyn_cast<AnyMetatypeType>(
            calleeInfo.OrigFnType->getSelfParameter().getArgumentType(
                IGF.IGM.getSILModule(), calleeInfo.OrigFnType,
                IGF.IGM.getMaximalTypeExpansionContext()))) {
      selfValue = getObjCClassForValue(IGF, selfValue, metatype);
    }

    return getObjCMethodCallee(IGF, objcMethod, selfValue,
                               std::move(calleeInfo));
  }

  case Kind::SingletonExplosion: {
    auto functionValue = getKnownSingletonExplosion();

    switch (calleeInfo.OrigFnType->getRepresentation()) {
    case SILFunctionType::Representation::Block:
      assert(!selfValue && "block function with self?");
      return getBlockPointerCallee(IGF, functionValue, std::move(calleeInfo));

    case SILFunctionType::Representation::ObjCMethod:
    case SILFunctionType::Representation::COMMethod:
    case SILFunctionType::Representation::CXXMethod:
    case SILFunctionType::Representation::Thick:
      llvm_unreachable("unexpected function with singleton representation");

    case SILFunctionType::Representation::WitnessMethod:
    case SILFunctionType::Representation::Thin:
    case SILFunctionType::Representation::Method:
    case SILFunctionType::Representation::KeyPathAccessorGetter:
    case SILFunctionType::Representation::KeyPathAccessorSetter:
    case SILFunctionType::Representation::KeyPathAccessorEquals:
    case SILFunctionType::Representation::KeyPathAccessorHash:
      return getSwiftFunctionPointerCallee(IGF, functionValue, selfValue,
                                           std::move(calleeInfo), false, false);
    case SILFunctionType::Representation::Closure:
      return getSwiftFunctionPointerCallee(IGF, functionValue, selfValue,
                                           std::move(calleeInfo), false, true);

    case SILFunctionType::Representation::CFunctionPointer:
      assert(!selfValue && "C function pointer has self?");
      return getCFunctionPointerCallee(IGF, functionValue,
                                       std::move(calleeInfo));
    }
    llvm_unreachable("bad kind");
  }

  case Kind::ExplosionVector: {
    auto vector = getKnownExplosionVector();
    assert(calleeInfo.OrigFnType->getRepresentation()
             == SILFunctionType::Representation::Thick);

    assert(!selfValue && "thick function pointer with self?");
    assert(vector.size() == 2 && "thick function pointer with size != 2");
    llvm::Value *functionValue = vector[0];
    llvm::Value *contextValue = vector[1];
    bool castToRefcountedContext = calleeInfo.OrigFnType->isTrivialNoEscape();
    return getSwiftFunctionPointerCallee(IGF, functionValue, contextValue,
                                         std::move(calleeInfo),
                                         castToRefcountedContext, true);
  }

  case LoweredValue::Kind::EmptyExplosion:
  case LoweredValue::Kind::Address:
  case LoweredValue::Kind::OwnedAddress:
  case LoweredValue::Kind::StackAddress:
  case LoweredValue::Kind::DynamicallyEnforcedAddress:
  case LoweredValue::Kind::CoroutineState:
    llvm_unreachable("not a valid callee");
  }
  llvm_unreachable("bad kind");
}

static std::unique_ptr<CallEmission> getCallEmissionForLoweredValue(
    IRGenSILFunction &IGF, const LoweredValue &lv, CalleeInfo &&info,
    llvm::Value *selfValue, WitnessMetadata *witnessMetadata) {
  auto origCalleeType = info.OrigFnType;
  auto substCalleeType = info.SubstFnType;

  Callee callee = lv.getCallee(IGF, selfValue, std::move(info));

  switch (origCalleeType->getRepresentation()) {
  case SILFunctionType::Representation::WitnessMethod: {
    auto wtable = emitWitnessTableForLoweredCallee(IGF, substCalleeType);
    witnessMetadata->SelfWitnessTable = wtable;
    break;
  }

  case SILFunctionType::Representation::ObjCMethod:
  case SILFunctionType::Representation::COMMethod:
  case SILFunctionType::Representation::CXXMethod:
  case SILFunctionType::Representation::Thick:
  case SILFunctionType::Representation::Block:
  case SILFunctionType::Representation::Thin:
  case SILFunctionType::Representation::CFunctionPointer:
  case SILFunctionType::Representation::Method:
  case SILFunctionType::Representation::Closure:
  case SILFunctionType::Representation::KeyPathAccessorGetter:
  case SILFunctionType::Representation::KeyPathAccessorSetter:
  case SILFunctionType::Representation::KeyPathAccessorEquals:
  case SILFunctionType::Representation::KeyPathAccessorHash:
    break;
  }

  auto callEmission = getCallEmission(IGF, selfValue, std::move(callee));
  if (IGF.CurSILFn->isThunk())
    callEmission->addFnAttribute(llvm::Attribute::NoInline);

  return callEmission;
}

/// Get the size passed to stackAlloc().
static llvm::Value *getStackAllocationSize(IRGenSILFunction &IGF,
                                           SILValue vCapacity,
                                           SILValue vStride,
                                           SourceLoc loc) {
  auto &Diags = IGF.IGM.Context.Diags;

  // Check for a negative capacity, which is invalid.
  auto capacity = IGF.getLoweredSingletonExplosion(vCapacity);
  std::optional<int64_t> capacityValue;
  if (auto capacityConst = dyn_cast<llvm::ConstantInt>(capacity)) {
    capacityValue = capacityConst->getSExtValue();
    if (*capacityValue < 0) {
      Diags.diagnose(loc, diag::temporary_allocation_size_negative);
    }
  }

  // Check for a negative stride, which should never occur because the caller
  // should always be using MemoryLayout<T>.stride to produce this value.
  auto stride = IGF.getLoweredSingletonExplosion(vStride);
  std::optional<int64_t> strideValue;
  if (auto strideConst = dyn_cast<llvm::ConstantInt>(stride)) {
    strideValue = strideConst->getSExtValue();
    if (*strideValue < 0) {
      llvm_unreachable("Builtin.stackAlloc() caller passed an invalid stride");
    }
  }

  // Get the byte count (the product of capacity and stride.)
  llvm::Value *result = nullptr;
  if (capacityValue && strideValue) {
    // For architectures narrower than 64 bits, the byte count must also fit in
    // a (signed) size value.
    auto maxByteCount = llvm::APInt::getSignedMaxValue(
      IGF.IGM.SizeTy->getBitWidth()).getSExtValue();

    int64_t byteCount = 0;
    if (llvm::MulOverflow(*capacityValue, *strideValue, byteCount) ||
        byteCount > maxByteCount) {
      Diags.diagnose(loc, diag::temporary_allocation_size_overflow);
      byteCount = 0;
    } else if (byteCount < 0) {
      // A negative byte count implies a negative capacity, which has already
      // been diagnosed above.
      byteCount = 0;
    }

    // The byte count is always representable as a size value here: an invalid
    // one has been replaced with zero after being diagnosed, so we never ask
    // APInt to hold a value that is out of range for SizeTy.
    result = llvm::ConstantInt::get(IGF.IGM.SizeTy, byteCount);

  } else {
    // If either value is not known at compile-time, preconditions must be
    // tested at runtime by Builtin.stackAlloc()'s caller. See
    // _byteCountForTemporaryAllocation(of:capacity:).
    result = IGF.Builder.CreateMul(capacity, stride);
  }

  if (auto constResult = dyn_cast<llvm::ConstantInt>(result)) {
    if (!constResult->getUniqueInteger().isZero())
      return constResult;
  }

  // If the caller requests a zero-byte allocation, allocate one byte instead
  // to ensure that the resulting pointer is valid and unique on the stack.
  return IGF.Builder.CreateIntrinsicCall(llvm::Intrinsic::umax,
    {IGF.IGM.SizeTy}, {llvm::ConstantInt::get(IGF.IGM.SizeTy, 1), result});
}

/// Get the alignment passed to stackAlloc() as a compile-time constant.
///
/// If the specified alignment is not known at compile time or is not valid,
/// the default maximum alignment is substituted.
static Alignment getStackAllocationAlignment(IRGenSILFunction &IGF,
                                             SILValue v,
                                             SourceLoc loc) {
  auto &Diags = IGF.IGM.Context.Diags;

  // Check for a non-positive alignment, which is invalid.
  auto align = IGF.getLoweredSingletonExplosion(v);
  if (auto alignConst = dyn_cast<llvm::ConstantInt>(align)) {
    auto alignValue = alignConst->getSExtValue();
    if (alignValue <= 0) {
      Diags.diagnose(loc, diag::temporary_allocation_alignment_not_positive);
    } else if (!llvm::isPowerOf2_64(alignValue)) {
      Diags.diagnose(loc, diag::temporary_allocation_alignment_not_power_of_2);
    } else {
      return Alignment(alignValue);
    }
  }

  // If the alignment is not known at compile-time, preconditions must be tested
  // at runtime by Builtin.stackAlloc()'s caller. See
  // _isStackAllocationSafe(byteCount:alignment:).
  return Alignment(MaximumAlignment);
}

static void emitBuiltinStackAlloc(IRGenSILFunction &IGF,
                                  swift::BuiltinInst *i) {
  // Stack-allocate a buffer with the specified size/alignment.
  auto loc = i->getLoc().getSourceLoc();
  auto size = getStackAllocationSize(
    IGF, i->getOperand(0), i->getOperand(1), loc);
  auto align = getStackAllocationAlignment(IGF, i->getOperand(2), loc);

  // Emit a static alloca if the size is constant.
  if (auto *constSize = dyn_cast<llvm::ConstantInt>(size)) {
    auto stackAddress =
      IGF.emitStaticByteArrayAlloca(constSize, align, "temp_alloc");
    IGF.setLoweredStackAddress(i, stackAddress);
    return;
  }

  auto stackAddress =
      IGF.emitDynamicAlloca(IGF.IGM.Int8Ty, size, align, DoesNotAllowTaskAlloc,
                            /*mallocTypeId=*/nullptr, "temp_alloc");
  IGF.setLoweredStackAddress(i, stackAddress);
}

static void emitBuiltinStackDealloc(IRGenSILFunction &IGF,
                                    swift::BuiltinInst *i) {
  // Deallocate a stack address previously allocated with the StackAlloc
  // builtin above.
  auto address = i->getOperand(0);
  auto stackAddress = IGF.getLoweredStackAddress(address);

  if (stackAddress.getAddress().isValid()) {
    IGF.emitStackDeallocation(stackAddress);
  }
}

static void emitBuiltinCreateSplitContinuation(IRGenSILFunction &IGF,
                                               swift::BuiltinInst *i) {
  // The storage of the continuation has a fixed size, so it doesn't depend on
  // the runtime's layout.
  StackAddress storage = IGF.emitStaticArrayAlloca(
      IGF.IGM.Int8PtrTy, IGF.IGM.getPointerSize(),
      IGF.IGM.getSize(Size(NumWords_SplitContinuation)),
      Alignment(Alignment_SplitContinuation), "split.continuation");

  // SILGen allocates the result and error buffers with an ordinary
  // alloc_stack, at the abstraction the resumers and the await use for them.
  Address result = IGF.getLoweredAddress(i->getOperand(0));
  // An error type with no storage, like Never, has no buffer to pass.
  SILType errorBufferType = i->getOperand(1)->getType();
  llvm::Value *error =
      IGF.getTypeInfo(errorBufferType)
              .isKnownEmpty(ResilienceExpansion::Maximal)
          ? llvm::ConstantPointerNull::get(IGF.IGM.OpaquePtrTy)
          : IGF.Builder.CreateBitOrPointerCast(
                IGF.getLoweredAddress(i->getOperand(1)).getAddress(),
                IGF.IGM.OpaquePtrTy);

  // The runtime needs the type of the error to unbox an error from code
  // compiled before typed errors. That code only exists where the ABI is
  // stable, so other platforms don't pass it.
  llvm::Value *errorType;
  if (IGF.IGM.Triple.isOSDarwin() &&
      !IGF.IGM.Context.LangOpts.hasFeature(Feature::Embedded)) {
    auto errorFormalType =
        i->getSubstitutions().getReplacementTypes()[1]->getCanonicalType();
    errorType = IGF.emitTypeMetadataRef(errorFormalType);
  } else {
    errorType = llvm::ConstantPointerNull::get(IGF.IGM.TypeMetadataPtrTy);
  }

  // No options are defined yet.
  auto *options =
      llvm::ConstantPointerNull::get(IGF.IGM.SwiftTaskOptionRecordPtrTy);

  auto *call = IGF.Builder.CreateCall(
      IGF.IGM.getContinuationInitSplitFunctionPointer(),
      {storage.getAddress().getAddress(),
       IGF.Builder.CreateBitOrPointerCast(result.getAddress(),
                                          IGF.IGM.OpaquePtrTy),
       error, errorType, options});
  call->setDoesNotThrow();
  call->setCallingConv(IGF.IGM.SwiftCC);

  IGF.SplitContinuationAllocations[i] = storage;

  auto &rawContTI = IGF.IGM.getRawUnsafeContinuationTypeInfo();
  Explosion out;
  out.add(IGF.Builder.CreateBitOrPointerCast(
      storage.getAddress().getAddress(), rawContTI.getStorageType()));
  IGF.setLoweredExplosion(i, out);
}

static void emitBuiltinDestroySplitContinuation(IRGenSILFunction &IGF,
                                                swift::BuiltinInst *i) {
  // The SIL verifier pairs the destroy with its create, so the operand is the
  // createSplitContinuation builtin itself.
  auto found = IGF.SplitContinuationAllocations.find(i->getOperand(0));
  assert(found != IGF.SplitContinuationAllocations.end() &&
         "destroySplitContinuation without its createSplitContinuation");
  IGF.emitDeallocateStaticAlloca(found->second);
}

static void emitBuiltinCreateAsyncTask(IRGenSILFunction &IGF,
                                       swift::BuiltinInst *i) {
  assert(i->getOperandValues().size() == 7 &&
         "createAsyncTask needs 7 operands");
  auto flags = IGF.getLoweredSingletonExplosion(i->getOperand(0));
  auto serialExecutor = IGF.getLoweredOptionalExplosion(i->getOperand(1));
  auto taskGroup = IGF.getLoweredOptionalExplosion(i->getOperand(2));
  auto taskExecutorUnowned = IGF.getLoweredOptionalExplosion(i->getOperand(3));
  auto taskExecutorOwned = IGF.getLoweredOptionalExplosion(i->getOperand(4));
  //   %11 = enum $Optional<UnsafeRawBufferPointer>, #Optional.some!enumelt, %10 : $UnsafeRawBufferPointer // user: %20
  auto taskName = IGF.getLoweredOptionalExplosion(i->getOperand(5));
  Explosion taskFunction = IGF.getLoweredExplosion(i->getOperand(6));

  auto taskAndContext =
    emitTaskCreate(IGF, flags, serialExecutor, taskGroup,
                   taskExecutorUnowned, taskExecutorOwned,
                   taskName,  taskFunction, i->getSubstitutions());
  Explosion out;
  out.add(taskAndContext.first);
  out.add(taskAndContext.second);
  IGF.setLoweredExplosion(i, out);
}

void IRGenSILFunction::visitBuiltinInst(swift::BuiltinInst *i) {
  const BuiltinInfo &builtin = getSILModule().getBuiltinInfo(i->getName());

  // Handle some builtins specially.
  switch (builtin.ID) {
  case BuiltinValueKind::StackAlloc:
  case BuiltinValueKind::UnprotectedStackAlloc:
    return emitBuiltinStackAlloc(*this, i);

  case BuiltinValueKind::StackDealloc:
    return emitBuiltinStackDealloc(*this, i);

  case BuiltinValueKind::CreateAsyncTask:
    return emitBuiltinCreateAsyncTask(*this, i);

  case BuiltinValueKind::CreateSplitContinuation:
    return emitBuiltinCreateSplitContinuation(*this, i);

  case BuiltinValueKind::DestroySplitContinuation:
    return emitBuiltinDestroySplitContinuation(*this, i);

  default:
    break;
  }

  // Otherwise, collect all the values into a single explosion and forward
  // over to the general path.
  auto argValues = i->getArguments();
  Explosion args;
  SmallVector<SILType, 4> argTypes;

  for (auto idx : indices(argValues)) {
    auto argValue = argValues[idx];

    // Builtin arguments should never be substituted, so use the value's type
    // as the parameter type.
    emitApplyArgument(*this, argValue, argValue->getType(), args);

    argTypes.push_back(argValue->getType());
  }

  Explosion result;
  emitBuiltinCall(*this, builtin, i, argTypes, args, result);

  setLoweredExplosion(i, result);
}

void IRGenSILFunction::visitApplyInst(swift::ApplyInst *i) {
  visitFullApplySite(i);
}

void IRGenSILFunction::visitTryApplyInst(swift::TryApplyInst *i) {
  visitFullApplySite(i);
}

void IRGenSILFunction::visitFullApplySite(FullApplySite site) {
  auto origCalleeType = site.getOrigCalleeType();
  auto substCalleeType = site.getSubstCalleeType();
  if (site.getOrigCalleeType()->isDifferentiable()) {
    origCalleeType = origCalleeType->getWithoutDifferentiability();
    substCalleeType = substCalleeType->getWithoutDifferentiability();
  }

  // If the callee is a differentiable function, we extract the original
  // function because we want to call the original function.
  std::optional<LoweredValue> diffCalleeOrigFnLV;
  if (site.getOrigCalleeType()->isDifferentiable()) {
    auto diffFnExplosion = getLoweredExplosion(site.getCallee());
    Explosion origFnExplosion;
    unsigned fieldSize = 1;
    if (origCalleeType->getRepresentation() ==
        SILFunctionTypeRepresentation::Thick) {
      fieldSize = 2;
    }
    origFnExplosion.add(diffFnExplosion.getRange(0, 0 + fieldSize));
    (void)diffFnExplosion.claimAll();
    diffCalleeOrigFnLV = LoweredValue(origFnExplosion);
  }

  const LoweredValue &calleeLV =
      diffCalleeOrigFnLV ? *diffCalleeOrigFnLV :
                            getLoweredValue(site.getCallee());

  auto args = site.getArguments();
  SILFunctionConventions origConv(origCalleeType, IGM.silConv);
  assert(origConv.getNumSILArguments() == args.size());

  // Extract 'self' if it needs to be passed as the context parameter.
  llvm::Value *selfValue = nullptr;
  if (hasSelfContextParameter(origCalleeType)) {
    SILValue selfArg = args.back();
    args = args.drop_back();

    if (selfArg->getType().isObject()) {
      selfValue = getLoweredSingletonExplosion(selfArg);
    } else if (origCalleeType->getRepresentation() ==
               SILFunctionTypeRepresentation::COMMethod) {
      // The foreign receiver is the interface pointer in the temporary,
      // rather than the address used to pass self in SIL.
      Address storage(getLoweredAddress(selfArg).getAddress(), IGM.Int8PtrTy,
                      IGM.getPointerAlignment());
      selfValue = Builder.CreateLoad(storage, "com.self");
    } else {
      selfValue = getLoweredAddress(selfArg).getAddress();
    }

    auto type = selfArg->getType().getASTType();
    if (origCalleeType->getRepresentation() ==
            SILFunctionTypeRepresentation::COMMethod &&
        type->is<ArchetypeType>() && !type->is<ExistentialArchetypeType>()) {
      auto *method = cast<COMMethodInst>(site.getCallee());
      auto *protocol =
          cast<ProtocolDecl>(method->getMember().getDecl()->getDeclContext());
      selfValue =
          emitGenericCOMInterfaceProjection(*this, selfValue, type, protocol);
    }
  }

  // Extract the implicit isolated parameter so that we can mask it as
  // appropriate.
  //
  // NOTE: We cannot just drop_front since we could be between the indirect
  // results and the parameters.
  std::optional<unsigned> implicitIsolatedParameterIndex;
  if (site.isNonisolatedNonsending()) {
    auto *iso = site.getIsolatedArgumentOperandOrNullPtr();
    assert(iso);
    implicitIsolatedParameterIndex = site.getAppliedArgIndex(*iso);
  }

  // Lower the arguments and return value in the callee's generic context.
  GenericContextScope scope(IGM,
                            origCalleeType->getInvocationGenericSignature());

  CalleeInfo info(origCalleeType, substCalleeType, site.getSubstitutionMap());

  Explosion llArgs;
  WitnessMetadata witnessMetadata;
  auto emission = getCallEmissionForLoweredValue(
      *this, calleeLV, std::move(info), selfValue, &witnessMetadata);

  if (site.hasIndirectSILResults()) {
    emission->setIndirectReturnAddress(getLoweredAddress(site.getIndirectSILResults()[0]));
  }

  emission->begin();

  auto &calleeFP = emission->getCallee().getFunctionPointer();

  // Allocate space for the coroutine buffer.
  std::optional<Address> coroutineBuffer;
  std::optional<CoroutineState::Implementation> coroImpl;
  switch (origCalleeType->getCoroutineKind()) {
  case SILCoroutineKind::None:
    break;

  case SILCoroutineKind::YieldOnce2: {
    assert(calleeFP.getKind().isCoroFunctionPointer());
    auto frame = emission->getCoroStaticFrame();
    auto *allocator = emission->getCoroAllocator();
    llArgs.add(frame.getAddress().getAddress());
    llArgs.add(allocator);
    coroImpl = {CoroutineState::CalleeAllocated{frame, allocator}};
    break;
  }
  case SILCoroutineKind::YieldOnce:
    coroutineBuffer = emitAllocYieldOnceCoroutineBuffer(*this);
    coroImpl = {CoroutineState::HeapAllocated{*coroutineBuffer}};
    break;

  case SILCoroutineKind::YieldMany:
    coroutineBuffer = emitAllocYieldManyCoroutineBuffer(*this);
    coroImpl = {CoroutineState::HeapAllocated{*coroutineBuffer}};
    break;
  }
  if (coroutineBuffer) {
    llArgs.add(coroutineBuffer->getAddress());
  }

  // Lower the SIL arguments to IR arguments.

  // Turn the formal SIL parameters into IR-gen things.
  clearForwardableArguments();

  for (auto index : indices(args)) {
    if (origConv.hasIndirectSILErrorResults() &&
        index == origConv.getNumIndirectSILResults()) {
      auto addr = getLoweredAddress(args[index]);
      emission->setIndirectTypedErrorResultSlot(addr.getAddress());
      continue;
    }

    emitApplyArgument(*this, args[index], emission->getParameterType(index),
                      llArgs, site.getInstruction(), index,
                      implicitIsolatedParameterIndex &&
                          *implicitIsolatedParameterIndex == index);
  }

  // Pass the generic arguments.
  if (hasPolymorphicParameters(origCalleeType) &&
      !calleeFP.shouldSuppressPolymorphicArguments()) {
    SubstitutionMap subMap = site.getSubstitutionMap();
    emitPolymorphicArguments(*this, origCalleeType,
                             subMap, &witnessMetadata, llArgs);

    // We currently only support non-async calls with profiling thunks.
    if (IGM.getOptions().UseProfilingMarkerThunks &&
        isa<FunctionRefInst>(site.getCallee()) &&
        !site.getOrigCalleeType()->isAsync() &&
        subMap.isEffectivelyGeneric() &&
        !subMap.getRecursiveProperties().hasPrimaryArchetype()) {
      emission->useProfilingThunk();
    }
  }

  // Add all those arguments.
  emission->setArgs(llArgs, false, &witnessMetadata);

  SILInstruction *i = site.getInstruction();

  Explosion result;
  emission->emitToExplosion(result, false);

  // We might have set forwardable arguments. Clear it for the next round.
  clearForwardableArguments();

  // For a simple apply, just bind the apply result to the result of the call.
  if (auto apply = dyn_cast<ApplyInst>(i)) {
    if (apply->hasAddressResult()) {
      setCorrespondingLoweredValues(apply->getResults(), result);
    } else {
      setLoweredExplosion(apply, result);
    }
    emission->end();

  // For begin_apply, we have to destructure the call.
  } else if (auto beginApply = dyn_cast<BeginApplyInst>(i)) {
    // Grab the continuation pointer.  This will still be an i8*.
    auto continuation = result.claimNext();

    setLoweredCoroutine(
        beginApply->getTokenResult(),
        {*coroImpl, continuation, emission->claimTemporaries()});

    setCorrespondingLoweredValues(beginApply->getYieldedValues(), result);

    emission->end();
  } else {
    auto tryApplyInst = cast<TryApplyInst>(i);

    // Load the error value.
    SILFunctionConventions substConv(substCalleeType, IGM.silConv);
    SILType errorType =
        substConv.getSILErrorType(IGM.getMaximalTypeExpansionContext());
    Address calleeErrorSlot = emission->getCalleeErrorSlot(
        errorType, /*isCalleeAsync=*/site.getOrigCalleeType()->isAsync());
    auto errorValue = Builder.CreateLoad(calleeErrorSlot);
    emission->end();

    auto &normalDest = getLoweredBB(tryApplyInst->getNormalBB());
    auto &errorDest = getLoweredBB(tryApplyInst->getErrorBB());

    // Zero the error slot to maintain the invariant that it always
    // contains null.  This will frequently become a dead store.
    auto nullError = llvm::Constant::getNullValue(errorValue->getType());

    // On targets that do not reserve a swifterror register, a typed error slot
    // has the error's concrete storage type, which may be a non-scalar
    // aggregate.  Such a value cannot be used with icmp/ptrtoint, and storing
    // its zero-initializer gets scalarized into invalid `extractvalue <agg>
    // null` sequences that crash instruction selection.  In that case operate
    // on an integer view of the slot of the same size instead.
    bool errorIsScalar = errorValue->getType()->isPointerTy() ||
                         errorValue->getType()->isIntegerTy();
    llvm::IntegerType *errorIntTy = nullptr;
    Address errorIntSlot;
    if (!errorIsScalar) {
      auto sizeInBits =
          IGM.DataLayout.getTypeSizeInBits(errorValue->getType());
      errorIntTy = llvm::IntegerType::get(IGM.getLLVMContext(),
                                          sizeInBits.getFixedValue());
      errorIntSlot = Address(calleeErrorSlot.getAddress(), errorIntTy,
                             calleeErrorSlot.getAlignment());
    }
    auto zeroErrorSlot = [&] {
      if (errorIsScalar)
        Builder.CreateStore(nullError, calleeErrorSlot);
      else
        Builder.CreateStore(llvm::ConstantInt::get(errorIntTy, 0),
                            errorIntSlot);
    };

    if (!tryApplyInst->getErrorBB()->getSinglePredecessorBlock()) {
      // Only do that here if we can't move the store to the error block.
      // See below.
      zeroErrorSlot();
    }
    auto hasTypedDirectError =
        substConv.isTypedError() && !substConv.hasIndirectSILErrorResults();
    llvm::BasicBlock *typedErrorLoadBB = nullptr;
    if (hasTypedDirectError) {
      typedErrorLoadBB = createBasicBlock("typed.error.load");
    }

    // If the error value is non-null, branch to the error destination.
    llvm::Value *hasError;
    if (errorIsScalar) {
      hasError = Builder.CreateICmpNE(errorValue, nullError);

      // Create a dummy use of 'errorValue' in the catch BB to workaround an
      // LLVM miscompile that ends up taking the wrong branch if there are no
      // uses of 'errorValue' in the catch block.
      // FIXME: Remove this when the following radar is fixed: rdar://116636601
      Builder.CreatePtrToInt(errorValue, IGM.IntPtrTy);
    } else {
      // Compare the raw storage bits against zero through the integer view.
      auto *errorBits = Builder.CreateLoad(errorIntSlot);
      hasError = Builder.CreateICmpNE(errorBits,
                                      llvm::ConstantInt::get(errorIntTy, 0));
    }

    // Precompute the value fed to the single error-edge PHI (see below) while
    // we are still in the predecessor block, before the conditional branch.
    // The PHI is typed with the error's native representation, which may differ
    // from the slot's storage type; reinterpret the slot through the PHI's type
    // when they disagree.
    llvm::Value *errorPHIValue = errorValue;
    if (!errorIsScalar && !typedErrorLoadBB && errorDest.phis.size() == 1) {
      auto *phiTy = errorDest.phis[0]->getType();
      if (errorPHIValue->getType() != phiTy) {
        Address phiSlot(calleeErrorSlot.getAddress(), phiTy,
                        calleeErrorSlot.getAlignment());
        errorPHIValue = Builder.CreateLoad(phiSlot);
      }
    }

    // Emit profile metadata if available.
    llvm::MDNode *Weights = nullptr;
    auto NormalBBCount = tryApplyInst->getNormalBBCount();
    auto ErrorBBCount = tryApplyInst->getErrorBBCount();
    if (NormalBBCount || ErrorBBCount)
      Weights = IGM.createProfileWeights(ErrorBBCount ? ErrorBBCount.getValue() : 0,
                                         NormalBBCount ? NormalBBCount.getValue() : 0);

    Builder.CreateCondBr(hasError,
                         typedErrorLoadBB ? typedErrorLoadBB : errorDest.bb,
                         normalDest.bb,
                         Weights);

    // Set up the PHI nodes on the normal edge.
    unsigned firstIndex = 0;
    addIncomingExplosionToPHINodes(*this, normalDest, firstIndex, result);
    assert(firstIndex == normalDest.phis.size());

    // Set up the PHI nodes on the error edge.
    if (!typedErrorLoadBB) {
      assert(errorDest.phis.size() == 1 ||
             (substConv.hasIndirectSILErrorResults() &&
              errorDest.phis.empty()));
      if (errorDest.phis.size() == 1)
        errorDest.phis[0]->addIncoming(errorPHIValue, Builder.GetInsertBlock());
    } else {
      Builder.emitBlock(typedErrorLoadBB);

      auto &errorTI = cast<LoadableTypeInfo>(IGM.getTypeInfo(errorType));
      auto silResultTy =
          substConv.getSILResultType(IGM.getMaximalTypeExpansionContext());
      ASSERT(!silResultTy.hasTypeParameter());
      auto &resultTI = cast<LoadableTypeInfo>(IGM.getTypeInfo(silResultTy));

      auto &resultSchema = resultTI.nativeReturnValueSchema(IGM);
      auto &errorSchema = errorTI.nativeReturnValueSchema(IGM);

      if (substConv.hasIndirectSILResults() ||
          substConv.hasIndirectSILErrorResults() ||
          resultSchema.requiresIndirect() ||
          errorSchema.shouldReturnTypedErrorIndirectly()) {
        Explosion errorValue;
        errorTI.loadAsTake(*this, getCalleeTypedErrorResultSlot(errorType),
                           errorValue);
        for (unsigned i = 0, e = errorDest.phis.size(); i != e; ++i) {
          errorDest.phis[i]->addIncoming(errorValue.claimNext(),
                                         Builder.GetInsertBlock());
        }
      } else {
        auto combined =
            combineResultAndTypedErrorType(IGM, resultSchema, errorSchema);
        if (auto &errorValue = emission->getTypedErrorExplosion()) {
          if (errorDest.phis.empty()) {
            errorValue->reset();
          } else {
            for (unsigned i = 0, e = errorDest.phis.size(); i != e; ++i) {
              errorDest.phis[i]->addIncoming(errorValue->claimNext(),
                                             Builder.GetInsertBlock());
            }
          }
        } else {
          llvm_unreachable("No explosion set for direct typed error result");
        }
      }

      Builder.CreateBr(errorDest.bb);
    }

    if (tryApplyInst->getErrorBB()->getSinglePredecessorBlock()) {
      // Zeroing out the error slot only in the error block increases the chance
      // that it will become a dead store.
      auto origBB = Builder.GetInsertBlock();
      Builder.SetInsertPoint(errorDest.bb);
      zeroErrorSlot();
      Builder.SetInsertPoint(origBB);
    }
  }
}

/// If the value is a @convention(witness_method) function, the context
/// is the witness table that must be passed to the call.
///
/// \param v A value of possibly-polymorphic SILFunctionType.
/// \param subs This is the set of substitutions that we are going to be
/// applying to 'v'.
static std::tuple<FunctionPointer, llvm::Value*, CanSILFunctionType>
getPartialApplicationFunction(IRGenSILFunction &IGF, SILValue v,
                              SubstitutionMap subs,
                              CanSILFunctionType substFnType) {
  LoweredValue &lv = IGF.getLoweredValue(v);
  auto fnType = v->getType().castTo<SILFunctionType>();

  switch (lv.kind) {
  case LoweredValue::Kind::Address:
  case LoweredValue::Kind::StackAddress:
  case LoweredValue::Kind::DynamicallyEnforcedAddress:
  case LoweredValue::Kind::OwnedAddress:
  case LoweredValue::Kind::EmptyExplosion:
  case LoweredValue::Kind::CoroutineState:
    llvm_unreachable("not a valid function");

  case LoweredValue::Kind::ObjCMethod:
    llvm_unreachable("objc method partial application shouldn't get here");

  case LoweredValue::Kind::FunctionPointer: {
    llvm::Value *context = nullptr;
    switch (fnType->getRepresentation()) {
    case SILFunctionTypeRepresentation::CFunctionPointer:
    case SILFunctionTypeRepresentation::Block:
    case SILFunctionTypeRepresentation::ObjCMethod:
    case SILFunctionTypeRepresentation::COMMethod:
    case SILFunctionTypeRepresentation::CXXMethod:
      llvm_unreachable("partial_apply of foreign functions not implemented");

    case SILFunctionTypeRepresentation::WitnessMethod:
      context = emitWitnessTableForLoweredCallee(IGF, substFnType);
      break;
    case SILFunctionTypeRepresentation::Thick:
    case SILFunctionTypeRepresentation::Thin:
    case SILFunctionTypeRepresentation::Method:
    case SILFunctionTypeRepresentation::Closure:
    case SILFunctionTypeRepresentation::KeyPathAccessorGetter:
    case SILFunctionTypeRepresentation::KeyPathAccessorSetter:
    case SILFunctionTypeRepresentation::KeyPathAccessorEquals:
    case SILFunctionTypeRepresentation::KeyPathAccessorHash:
      break;
    }

    auto fn = lv.getFunctionPointer();
    return std::make_tuple(fn, context, fnType);
  }
  case LoweredValue::Kind::SingletonExplosion: {
    llvm::Value *fnPtr = lv.getKnownSingletonExplosion();
    auto fn = FunctionPointer::forExplosionValue(IGF, fnPtr, fnType);
    llvm::Value *context = nullptr;
    auto repr = fnType->getRepresentation();
    assert(repr != SILFunctionType::Representation::Block &&
           "partial apply of block not implemented");
    if (repr == SILFunctionType::Representation::WitnessMethod) {
      context = emitWitnessTableForLoweredCallee(IGF, substFnType);
    }
    return std::make_tuple(fn, context, fnType);
  }
  case LoweredValue::Kind::ExplosionVector: {
    assert(fnType->getRepresentation()
             == SILFunctionType::Representation::Thick);
    Explosion ex = lv.getExplosion(IGF, v->getType());
    llvm::Value *fnPtr = ex.claimNext();
    auto fn = FunctionPointer::forExplosionValue(IGF, fnPtr, fnType);
    llvm::Value *context = ex.claimNext();
    return std::make_tuple(fn, context, fnType);
  }
  }
  llvm_unreachable("bad kind");
}

// A "simple" partial_apply is one where the argument can be directly
// adopted as the context of the result closure.
static bool isSimplePartialApply(IRGenFunction &IGF, PartialApplyInst *i) {
  // The callee type must use the `method` convention.
  auto calleeTy = i->getCallee()->getType().castTo<SILFunctionType>();
  auto resultTy = i->getFunctionType();

  if (calleeTy->getRepresentation() != SILFunctionTypeRepresentation::Method)
    return false;

  // Partially applying a polymorphic function entails capturing its generic
  // arguments (it is not legal to leave any polymorphic arguments unbound)
  // which means that both self and those generic arguments would need to be
  // captured.
  if (calleeTy->isPolymorphic())
    return false;

  // There should be one applied argument.
  // (This is a bit stricter than necessary, because empty arguments could be
  // ignored, and for noescape closures, any amount of data less than a pointer
  // in size can be blobbed into a single context word, but those will be
  // handled by a simplification pass in SIL.)
  if (i->getNumArguments() != 1)
    return false;
  // The closure application is going to expect to pass the context in swiftself
  // only methods where the call to `hasSelfContextParameter` returns true will
  // use swiftself for the self parameter.
  if (!hasSelfContextParameter(calleeTy))
    return false;

  auto appliedParam = calleeTy->getParameters().back();
  if (resultTy->isNoEscape()) {
    // A trivial closure accepts an unowned or guaranteed argument, possibly
    // direct or indirect.
    switch (appliedParam.getConvention()) {
    case ParameterConvention::Indirect_Inout:
    case ParameterConvention::Indirect_In_Guaranteed:
    case ParameterConvention::Indirect_InoutAliasable:
      // Indirect arguments are trivially word sized.
      return true;

    case ParameterConvention::Direct_Guaranteed:
    case ParameterConvention::Direct_Unowned: {
      // Is the direct argument a single word-sized value?
      auto argSchema = IGF.IGM.getTypeInfo(i->getArgument(0)->getType())
                          .getSchema();
      if (argSchema.size() != 1)
        return false;

      if (argSchema[0].getScalarType()->getPrimitiveSizeInBits()
            != IGF.IGM.getPointerSize().getValueInBits())
        return false;

      return true;
    }
    default:
      return false;
    }
  } else {
    // An escaping closure argument's convention should match the callee
    // convention of the result.
    if (resultTy->getCalleeConvention() != appliedParam.getConvention()) {
      return false;
    }
    assert(!isIndirectFormalParameter(resultTy->getCalleeConvention()));

    auto &argInfo = IGF.IGM.getTypeInfo(i->getArgument(0)->getType());

    if (!argInfo.isSingleSwiftRetainablePointer(ResilienceExpansion::Maximal))
      return false;

    return true;
  }
}

void IRGenSILFunction::visitPartialApplyInst(swift::PartialApplyInst *i) {
  SILValue v(i);

  if (isSimplePartialApply(*this, i)) {
    Explosion function;

    auto &ti = IGM.getTypeInfo(v->getType());
    auto schema = ti.getSchema();
    assert(schema.size() == 2);
    auto calleeTy = schema[0].getScalarType();
    auto contextTy = schema[1].getScalarType();
    auto callee = getLoweredExplosion(i->getCallee());
    auto calleeValue = callee.claimNext();
    assert(callee.empty());
    calleeValue = Builder.CreateBitOrPointerCast(calleeValue, calleeTy);

    // Re-sign the implementation pointer as a closure entry point.
    auto calleeFn = FunctionPointer::forExplosionValue(*this, calleeValue,
                                                       i->getOrigCalleeType());
    function.add(calleeFn.getExplosionValue(*this, i->getFunctionType()));

    Explosion context;
    for (auto arg : i->getArguments()) {
      auto &value = getLoweredValue(arg);

      if (value.isAddress()) {
        context.add(value.getAnyAddress().getAddress());
      } else {
        getLoweredExplosion(arg, context);
      }
    }
    auto contextValue = context.claimNext();
    assert(context.empty());
    contextValue = Builder.CreateBitOrPointerCast(contextValue, contextTy);
    function.add(contextValue);

    setLoweredExplosion(v, function);
    return;
  }


  // NB: We collect the arguments under the substituted type.
  auto args = i->getArguments();
  auto calleeTy = i->getSubstCalleeType();
  auto params = calleeTy->getParameters();
  params = params.slice(params.size() - args.size(), args.size());

  Explosion llArgs;

  auto &lv = getLoweredValue(i->getCallee());

  // Lower the parameters in the callee's generic context.
  {
    GenericContextScope scope(IGM,
                            i->getOrigCalleeType()->getSubstGenericSignature());
    for (auto index : indices(args)) {
      auto paramTy = IGM.silConv.getSILType(
          params[index], calleeTy, IGM.getMaximalTypeExpansionContext());
      assert(args[index]->getType() == paramTy);
      emitApplyArgument(*this, args[index], paramTy, llArgs);
    }
  }

  if (lv.kind == LoweredValue::Kind::ObjCMethod) {
    // Objective-C partial applications require a different path. There's no
    // actual function pointer to capture, and we semantically can't cache
    // dispatch, so we need to perform the message send in the partial
    // application thunk.
    auto &objcMethod = lv.getObjCMethod();
    assert(i->getArguments().size() == 1 &&
           "only partial application of objc method to self implemented");
    assert(llArgs.size() == 1 &&
           "objc partial_apply argument is not a single retainable pointer?!");
    llvm::Value *selfVal = llArgs.claimNext();

    // LoadableByAddress may have inserted convert_function instructions that
    // rewrite large types in the method's signature to be passed indirectly
    // (see visitConvertFunctionInst). The message send itself still has to
    // use the original foreign signature.
    SILValue method = i->getCallee();
    while (auto *cvt = dyn_cast<ConvertFunctionInst>(method))
      method = cvt->getOperand();

    Explosion function;
    emitObjCPartialApplication(*this,
                               objcMethod,
                               method->getType().castTo<SILFunctionType>(),
                               i->getType().castTo<SILFunctionType>(),
                               selfVal,
                               i->getArguments()[0]->getType(),
                               function);
    setLoweredExplosion(i, function);
    return;
  }

  // Get the function value.
  auto result = getPartialApplicationFunction(*this, i->getCallee(),
                                              i->getSubstitutionMap(),
                                              i->getSubstCalleeType());
  FunctionPointer calleeFn = std::get<0>(result);
  llvm::Value *innerContext = std::get<1>(result);
  CanSILFunctionType origCalleeTy = std::get<2>(result);

  // Create the thunk and function value.
  Explosion function;
  auto closureStackAddr = emitFunctionPartialApplication(
      *this, *CurSILFn, calleeFn, innerContext, llArgs, params,
      i->getSubstitutionMap(), origCalleeTy, i->getSubstCalleeType(),
      i->getType().castTo<SILFunctionType>(), function, false,
      i->isStackAllocationNested());
  setLoweredExplosion(v, function);

  if (closureStackAddr) {
    assert(i->isOnStack());
    LoweredPartialApplyAllocations[v] = *closureStackAddr;
  }
}

void IRGenSILFunction::visitIntegerLiteralInst(swift::IntegerLiteralInst *i) {
  Explosion e;
  if (i->getType().is<BuiltinIntegerLiteralType>()) {
    auto pair = emitConstantIntegerLiteral(IGM, i);
    e.add(pair.Data);
    e.add(pair.Flags);
  } else {
    llvm::Value *constant = emitConstantInt(IGM, i);
    e.add(constant);
  }
  setLoweredExplosion(i, e);
}

void IRGenSILFunction::visitFloatLiteralInst(swift::FloatLiteralInst *i) {
  llvm::Value *constant = emitConstantFP(IGM, i);
  Explosion e;
  e.add(constant);
  setLoweredExplosion(i, e);
}

void IRGenSILFunction::visitStringLiteralInst(swift::StringLiteralInst *i) {
  llvm::Value *addr;

  // Emit a load of a selector.
  if (i->getEncoding() == swift::StringLiteralInst::Encoding::ObjCSelector)
    addr = emitObjCSelectorRefLoad(i->getValue());
  else
    addr = emitAddrOfConstantString(IGM, i);

  Explosion e;
  e.add(addr);
  setLoweredExplosion(i, e);
}

void IRGenSILFunction::visitUnreachableInst(swift::UnreachableInst *i) {
  if (isAsync()) {
    emitCoroutineOrAsyncExit(false);
    return;
  }
  Builder.CreateUnreachable();
}

void IRGenFunction::emitCoroutineOrAsyncExit(bool isUnwind) {
  if (IGM.DebugInfo)
    IGM.DebugInfo->setCurrentLoc(Builder, getDebugScope(),
                                 RegularLocation::getAutoGeneratedLocation());
  // LLVM's retcon lowering assumes the unwind destination cannot return back to
  // caller and must terminate the process, which is incompatible with the Swift
  // model. To avoid this, use the normal LLVM coroutine termination.

  // If the coroutine exit block already exists, branch to it.
  if (auto *coroEndBB = getCoroutineExitBlock()) {
    auto *unwindBB = Builder.GetInsertBlock();
    Builder.CreateBr(coroEndBB);

    if (!isAsync()) {
      // For yield_once coroutines, it's also necessary to specify undef results
      // on the unwind path. TODO: get rid of these phis.
      for (auto &phi : coroutineResults)
        cast<llvm::PHINode>(phi)->addIncoming(llvm::UndefValue::get(phi->getType()),
                                              unwindBB);
    }

    return;
  }

  // Otherwise, create it and branch to it.
  llvm::BasicBlock *coroEndBB = createBasicBlock("coro.end");
  setCoroutineExitBlock(coroEndBB);
  Builder.CreateBr(coroEndBB);
  Builder.emitBlock(coroEndBB);

  if (isAsync())
    Builder.CreateIntrinsicCall(llvm::Intrinsic::coro_end_async,
                                { getCoroutineHandle(), Builder.getFalse()});
  else
    // Do not bother about results here, normal result emission code would
    // update token value.
    Builder.CreateIntrinsicCall(llvm::Intrinsic::coro_end,
                                { getCoroutineHandle(), Builder.getFalse(),
                                  llvm::ConstantTokenNone::get(Builder.getContext())});

  Builder.CreateUnreachable();
}

static void emitReturnInst(IRGenSILFunction &IGF,
                           SILType resultTy,
                           Explosion &result,
                           CanSILFunctionType fnType,
                           bool mayPeepholeLoad) {
  SILFunctionConventions conv(IGF.CurSILFn->getLoweredFunctionType(),
                              IGF.IGM.silConv);

  auto getNullErrorValue = [&] () -> llvm::Value* {
    if (!conv.isTypedError()) {
      auto errorResultType = IGF.CurSILFn->mapTypeIntoEnvironment(
          conv.getSILErrorType(IGF.IGM.getMaximalTypeExpansionContext()));
      auto errorType =
          cast<llvm::PointerType>(IGF.IGM.getStorageType(errorResultType));
      return llvm::ConstantPointerNull::get(errorType);
    }
    return llvm::ConstantPointerNull::get(IGF.IGM.Int8PtrTy);
  };

  // If we're generating a coroutine, just call coro.end.
  if (IGF.isCoroutine() && !IGF.isAsync()) {
    if (fnType->getCoroutineKind() == SILCoroutineKind::YieldOnce) {
      assert(IGF.CurSILFn->getLoweredFunctionType()->getLanguage() ==
             SILFunctionLanguage::Swift);
      auto funcResultType = IGF.CurSILFn->mapTypeIntoEnvironment(
        conv.getSILResultType(IGF.IGM.getMaximalTypeExpansionContext()));

      emitYieldOnceCoroutineResult(IGF, result, funcResultType, resultTy);
      return;
    }

    assert(result.empty() &&
           "coroutines do not currently support non-void returns");
    IGF.emitCoroutineOrAsyncExit(false);
    return;
  }

  if (conv.hasAddressResult()) {
    assert(IGF.CurSILFn->getLoweredFunctionType()->getLanguage() ==
           SILFunctionLanguage::Swift);
    auto funcResultType = IGF.CurSILFn->mapTypeIntoEnvironment(
        conv.getSILResultType(IGF.IGM.getMaximalTypeExpansionContext()));

    emitAddressResult(IGF, result, funcResultType, resultTy);
    return;
  }

  // The invariant on the out-parameter is that it's always zeroed, so
  // there's nothing to do here.

  // Even if SIL has a direct return, the IR-level calling convention may
  // require an indirect return.
  if (IGF.IndirectReturn.isValid()) {
    auto &retTI = cast<LoadableTypeInfo>(IGF.getTypeInfo(resultTy));
    retTI.initialize(IGF, result, IGF.IndirectReturn, false);
    auto asyncLayout = getAsyncContextLayout(IGF);
    if (!IGF.isAsync()) {
      IGF.Builder.CreateRetVoid();
      return;
    } else {
      if (fnType->hasErrorResult()) {
        SmallVector<llvm::Value *, 16> nativeResultsStorage;
        nativeResultsStorage.push_back(getNullErrorValue());
        return emitAsyncReturn(
            IGF, asyncLayout, fnType,
            std::optional<llvm::ArrayRef<llvm::Value *>>(nativeResultsStorage));
      }

      return emitAsyncReturn(IGF, asyncLayout, fnType, std::nullopt);
    }
  }

  auto funcResultType = IGF.CurSILFn->mapTypeIntoEnvironment(
      conv.getSILResultType(IGF.IGM.getMaximalTypeExpansionContext()));

  SILType funcErrorType;
  if (fnType->hasErrorResult() && conv.isTypedError() &&
      !conv.hasIndirectSILResults() && !conv.hasIndirectSILErrorResults()) {
    funcErrorType = IGF.CurSILFn->mapTypeIntoEnvironment(
        conv.getSILErrorType(IGF.IGM.getMaximalTypeExpansionContext()));
  }

  if (IGF.isAsync()) {
    // If we're generating an async function, store the result into the buffer.
    auto asyncLayout = getAsyncContextLayout(IGF);
    Explosion error;
    if (fnType->hasErrorResult()) {
      error.add(getNullErrorValue());
    }

    emitAsyncReturn(IGF, asyncLayout, funcResultType,
                    fnType, result, error, funcErrorType);
  } else {
    auto funcLang = IGF.CurSILFn->getLoweredFunctionType()->getLanguage();
    auto swiftCCReturn = funcLang == SILFunctionLanguage::Swift;
    assert(swiftCCReturn ||
           funcLang == SILFunctionLanguage::C && "Need to handle all cases");
    IGF.emitScalarReturn(resultTy, funcResultType, result, swiftCCReturn,
                         /*isOutlined=*/false, mayPeepholeLoad, funcErrorType);
  }
}

static bool canPeepholeLoadToReturn(IRGenModule &IGM, swift::ReturnInst *r) {
    auto *load = dyn_cast<LoadInst>(r->getOperand());
    if (!load)
        return false;

    // Later code can't deal with projections.
    if (!isa<AllocStackInst>(load->getOperand()))
        return false;

    if (load->getParent() != r->getParent())
        return false;

    for (auto it = ++load->getIterator(), e = r->getIterator(); it != e; ++it) {
        if (it->mayHaveSideEffects()) {
            if (auto *dealloc = dyn_cast<DeallocStackInst>(&*it)) {
                auto &ti = IGM.getTypeInfo(
                                           dealloc->getOperand()->getType().getObjectType());
                if (!ti.isLoadable())
                    return false;
                continue;
            }
            return false;
        }
    }
    return true;
}

void IRGenSILFunction::visitReturnInst(swift::ReturnInst *i) {
  Explosion result = getLoweredExplosion(i->getOperand());

  // Implicitly autorelease the return value if the function's result
  // convention is autoreleased.
  auto fnConv = CurSILFn->getConventions();
  if (fnConv.getNumDirectSILResults() == 1
      && (fnConv.getDirectSILResults().begin()->getConvention()
          == ResultConvention::Autoreleased)) {
    Explosion temp;
    temp.add(emitObjCAutoreleaseReturnValue(*this, result.claimNext()));
    result = std::move(temp);
  }

  bool mayPeepholeLoad = canPeepholeLoadToReturn(IGM, i);

  emitReturnInst(*this, i->getOperand()->getType(), result,
                 i->getFunction()->getLoweredFunctionType(),
                 mayPeepholeLoad);
}

void IRGenSILFunction::visitThrowInst(swift::ThrowInst *i) {
  SILFunctionConventions conv(CurSILFn->getLoweredFunctionType(),
                              IGM.silConv);
  assert(!conv.hasIndirectSILErrorResults());

  if (!isAsync()) {
    auto fnTy = CurFn->getFunctionType();
    auto retTy = fnTy->getReturnType();
    if (conv.isTypedError()) {
      llvm::Constant *flag = llvm::ConstantInt::get(IGM.IntPtrTy, 1);
      flag = llvm::ConstantExpr::getIntToPtr(flag, IGM.Int8PtrTy);
      Explosion errorResult = getLoweredExplosion(i->getOperand());
      auto silErrorTy = CurSILFn->mapTypeIntoEnvironment(
          conv.getSILErrorType(IGM.getMaximalTypeExpansionContext()));
      auto &errorTI = cast<LoadableTypeInfo>(IGM.getTypeInfo(silErrorTy));

      auto silResultTy = CurSILFn->mapTypeIntoEnvironment(
          conv.getSILResultType(IGM.getMaximalTypeExpansionContext()));

      if (silErrorTy.getASTType()->isNever()) {
        emitTrap("Never can't be initialized", true);
        return;
      } else {
        auto &resultTI = cast<LoadableTypeInfo>(IGM.getTypeInfo(silResultTy));
        auto &resultSchema = resultTI.nativeReturnValueSchema(IGM);
        auto &errorSchema = errorTI.nativeReturnValueSchema(IGM);

        Builder.CreateStore(flag, getCallerErrorResultSlot());
        if (conv.hasIndirectSILResults() || conv.hasIndirectSILErrorResults() ||
            resultSchema.requiresIndirect() ||
            errorSchema.shouldReturnTypedErrorIndirectly()) {
          errorTI.initialize(*this, errorResult,
                             getCallerTypedErrorResultSlot(), false);
        } else {
          auto combined =
              combineResultAndTypedErrorType(IGM, resultSchema, errorSchema);
          Explosion nativeAgg;
          buildDirectError(*this, combined, errorSchema, silErrorTy,
                           errorResult,
                           /*forAsync*/ false, nativeAgg);

          emitScalarReturn(combined.combinedTy, nativeAgg);
          return;
        }
      }
    } else {
      Explosion errorResult = getLoweredExplosion(i->getOperand());
      Builder.CreateStore(errorResult.claimNext(), getCallerErrorResultSlot());
    }

    // Create a normal return, but leaving the return value undefined.
    if (retTy->isVoidTy()) {
      Builder.CreateRetVoid();
    } else {
      Builder.CreateRet(llvm::UndefValue::get(retTy));
    }

  // Async functions just return to the continuation.
  } else {
    // Store the exception to the error slot.
    auto exn = getLoweredExplosion(i->getOperand());

    auto layout = getAsyncContextLayout(*this);
    auto funcResultType = CurSILFn->mapTypeIntoEnvironment(
        conv.getSILResultType(IGM.getMaximalTypeExpansionContext()));
    SILType funcErrorType;

    if (conv.isTypedError()) {
      funcErrorType = CurSILFn->mapTypeIntoEnvironment(
          conv.getSILErrorType(IGM.getMaximalTypeExpansionContext()));
      auto &errorTI = cast<LoadableTypeInfo>(IGM.getTypeInfo(funcErrorType));

      auto &resultTI = cast<LoadableTypeInfo>(IGM.getTypeInfo(funcResultType));
      auto &resultSchema = resultTI.nativeReturnValueSchema(IGM);
      auto &errorSchema = errorTI.nativeReturnValueSchema(IGM);

      llvm::Constant *flag = llvm::ConstantInt::get(IGM.IntPtrTy, 1);
      flag = llvm::ConstantExpr::getIntToPtr(flag, IGM.Int8PtrTy);

      if (conv.hasIndirectSILResults() || conv.hasIndirectSILErrorResults() ||
          resultSchema.requiresIndirect() ||
          errorSchema.shouldReturnTypedErrorIndirectly()) {
        errorTI.initialize(*this, exn, getCallerTypedErrorResultSlot(), false);
      } else {
        Explosion nativeAgg;
        auto combined =
            combineResultAndTypedErrorType(IGM, resultSchema, errorSchema);
        buildDirectError(*this, combined, errorSchema, funcErrorType, exn,
                         /*forAsync*/ true, nativeAgg);
        assert(exn.empty() && "Unclaimed typed error results");

        SmallVector<llvm::Value *, 16> nativeResultArgs;
        while (!nativeAgg.empty()) {
          nativeResultArgs.push_back(nativeAgg.claimNext());
        }
        nativeResultArgs.push_back(flag);

        emitAsyncReturn(*this, layout,
                        i->getFunction()->getLoweredFunctionType(),
                        nativeResultArgs);

        return;
      }

      assert(exn.empty() && "Unclaimed typed error results");
      exn.reset();
      exn.add(flag);
    }

    Explosion empty;
    emitAsyncReturn(*this, layout, funcResultType,
                    i->getFunction()->getLoweredFunctionType(), empty,
                    exn, funcErrorType);
  }
}

void IRGenSILFunction::visitThrowAddrInst(swift::ThrowAddrInst *i) {
  SILFunctionConventions conv(CurSILFn->getLoweredFunctionType(),
                              IGM.silConv);
  assert(conv.isTypedError());
  assert(conv.hasIndirectSILErrorResults());

  if (!isAsync()) {
    llvm::Constant *flag = llvm::ConstantInt::get(IGM.IntPtrTy, 1);
    flag = llvm::ConstantExpr::getIntToPtr(flag, IGM.Int8PtrTy);
    Builder.CreateStore(flag, getCallerErrorResultSlot());

    // Create a normal return, but leaving the return value undefined.
    auto fnTy = CurFn->getFunctionType();
    auto retTy = fnTy->getReturnType();
    if (retTy->isVoidTy()) {
      Builder.CreateRetVoid();
    } else {
      Builder.CreateRet(llvm::UndefValue::get(retTy));
    }

  // Async functions just return to the continuation.
  } else {
    auto layout = getAsyncContextLayout(*this);
    auto funcResultType = CurSILFn->mapTypeIntoEnvironment(
        conv.getSILResultType(IGM.getMaximalTypeExpansionContext()));
    auto funcErrorType = CurSILFn->mapTypeIntoEnvironment(
        conv.getSILErrorType(IGM.getMaximalTypeExpansionContext()));

    llvm::Constant *flag = llvm::ConstantInt::get(IGM.IntPtrTy, 1);
    flag = llvm::ConstantExpr::getIntToPtr(flag, IGM.Int8PtrTy);

    Explosion exn;
    exn.add(flag);

    Explosion empty;
    emitAsyncReturn(*this, layout, funcResultType,
                    i->getFunction()->getLoweredFunctionType(), empty,
                    exn, funcErrorType);
  }
}

void IRGenSILFunction::visitUnwindInst(swift::UnwindInst *i) {
  // Call coro.end marking unwind return
  emitCoroutineOrAsyncExit(true);
}

void IRGenSILFunction::visitYieldInst(swift::YieldInst *i) {
  auto coroutineType = CurSILFn->getLoweredFunctionType();
  SILFunctionConventions coroConv(coroutineType, IGM.silConv);

  GenericContextScope scope(IGM, coroutineType->getInvocationGenericSignature());

  // Collect all the yielded values.
  Explosion values;
  auto yieldedValues = i->getYieldedValues();
  auto yields = coroutineType->getYields();
  assert(yieldedValues.size() == yields.size());
  for (auto idx : indices(yieldedValues)) {
    SILValue value = yieldedValues[idx];
    SILParameterInfo yield = yields[idx];
    emitApplyArgument(
        *this, value,
        coroConv.getSILType(yield, IGM.getMaximalTypeExpansionContext()),
        values);
  }

  // Emit the yield intrinsic.
  auto isUnwind = emitYield(*this, coroutineType, values);

  // Branch to the appropriate destination.
  auto unwindBB = getLoweredBB(i->getUnwindBB()).bb;
  auto resumeBB = getLoweredBB(i->getResumeBB()).bb;

  // Predict no unwind happens.
  isUnwind =
      IGM.getSILModule().getOptions().EnableThrowsPrediction ?
      Builder.CreateExpectCond(IGM, isUnwind, false) : isUnwind;

  Builder.CreateCondBr(isUnwind, unwindBB, resumeBB);
}

void IRGenSILFunction::visitBeginApplyInst(BeginApplyInst *i) {
  visitFullApplySite(i);
}

void IRGenSILFunction::visitEndApplyInst(EndApplyInst *i) {
  visitEndApply(i->getBeginApply(), i);
}

void IRGenSILFunction::visitAbortApplyInst(AbortApplyInst *i) {
  visitEndApply(i->getBeginApply());
}

void IRGenSILFunction::visitEndApply(BeginApplyInst *i, EndApplyInst *ei) {
  const auto &coroutine = getLoweredCoroutine(i->getTokenResult());
  bool isAbort = ei == nullptr;

  // Lower the return value in the callee's generic context.
  auto origCalleeType = i->getOrigCalleeType();
  GenericContextScope scope(IGM, origCalleeType->getInvocationGenericSignature());

  auto sig = Signature::forCoroutineContinuation(IGM, origCalleeType);

  // Cast the continuation pointer to the right function pointer type.
  auto continuation = coroutine.Continuation;
  continuation = Builder.CreateBitCast(continuation, IGM.PtrTy);

  auto schemaAndEntity =
    getCoroutineResumeFunctionPointerAuth(IGM, origCalleeType);
  auto pointerAuth = PointerAuthInfo::emit(*this, schemaAndEntity.first,
                                           coroutine.getBuffer().getAddress(),
                                           schemaAndEntity.second);
  auto callee = FunctionPointer::createSigned(
      FunctionPointerKind::BasicKind::Function, continuation, pointerAuth, sig);

  llvm::CallInst *call = nullptr;
  if (coroutine.isCalleeAllocated()) {
    call = Builder.CreateCall(
        callee, {coroutine.getBuffer().getAddress(), coroutine.getAllocator()});
  } else {
    call = Builder.CreateCall(callee,
                              {coroutine.getBuffer().getAddress(),
                               llvm::ConstantInt::get(IGM.Int1Ty, isAbort)});
  }

  // Destroy the temporaries before setting the lowered value for `ei`, since
  // `setLoweredExplosion` will insert into the LoweredValues DenseMap and
  // invalidate the `coroutine` reference.
  coroutine.Temporaries.destroyAll(*this);
  if (coroutine.isCalleeAllocated()) {
    // Callee-allocated frames are deallocated at dealloc_stacks.
  } else {
    emitDeallocYieldOnceCoroutineBuffer(*this, coroutine.getBuffer());
  }

  if (!isAbort) {
    auto resultType = call->getType();
    Explosion e;
    if (!resultType->isVoidTy()) {
      // FIXME: Do we need to handle ABI-related conversions here?
      // It seems we cannot have C function convention for coroutines, etc.
      extractScalarResults(*this, resultType, call, e);
    }
    // NOTE: This inserts a new entry into the LoweredValues DenseMap,
    // invalidating the reference held by `coroutine`.
    setLoweredExplosion(ei, e);
  }
}

static llvm::BasicBlock *emitBBMapForSwitchValue(
        IRGenSILFunction &IGF,
        SmallVectorImpl<std::pair<SILValue, llvm::BasicBlock*>> &dests,
        SwitchValueInst *inst) {
  for (unsigned i = 0, e = inst->getNumCases(); i < e; ++i) {
    auto casePair = inst->getCase(i);
    dests.push_back({casePair.first, IGF.getLoweredBB(casePair.second).bb});
  }

  llvm::BasicBlock *defaultDest = nullptr;
  if (inst->hasDefault())
    defaultDest = IGF.getLoweredBB(inst->getDefaultBB()).bb;
  return defaultDest;
}

static llvm::ConstantInt *
getSwitchCaseValue(IRGenFunction &IGF, SILValue val) {
  auto *IL = cast<IntegerLiteralInst>(val);
  return cast<llvm::ConstantInt>(emitConstantInt(IGF.IGM, IL));
}

static void
emitSwitchValueDispatch(IRGenSILFunction &IGF,
                        SILType ty,
                        Explosion &value,
                        ArrayRef<std::pair<SILValue, llvm::BasicBlock*>> dests,
                        llvm::BasicBlock *defaultDest) {
  // Create an unreachable block for the default if the original SIL
  // instruction had none.
  bool unreachableDefault = false;
  if (!defaultDest) {
    unreachableDefault = true;
    defaultDest = llvm::BasicBlock::Create(IGF.IGM.getLLVMContext());
  }

  if (ty.is<BuiltinIntegerType>()) {
    auto *discriminator = value.claimNext();
    auto *i = IGF.Builder.CreateSwitch(discriminator, defaultDest,
                                     dests.size());
    for (auto &dest : dests)
      i->addCase(getSwitchCaseValue(IGF, dest.first), dest.second);
  } else {
    // Get the value we're testing, which is a function.
    llvm::Value *val;
    llvm::BasicBlock *nextTest = nullptr;
    if (ty.is<SILFunctionType>()) {
      val = value.claimNext();   // Function pointer.
      //values.claimNext();         // Ignore the data pointer.
    } else {
      llvm_unreachable("switch_value operand has an unknown type");
    }

    for (int i = 0, e = dests.size(); i < e; ++i) {
      auto casePair = dests[i];
      llvm::Value *caseval;
      auto casevalue = IGF.getLoweredExplosion(casePair.first);
      if (casePair.first->getType().is<SILFunctionType>()) {
        caseval = casevalue.claimNext();   // Function pointer.
        //values.claimNext();         // Ignore the data pointer.
      } else {
        llvm_unreachable("switch_value operand has an unknown type");
      }

      // Compare operand with a case tag value.
      llvm::Value *cond = IGF.Builder.CreateICmp(llvm::CmpInst::ICMP_EQ,
                                                 val, caseval);

      if (i == e -1 && !unreachableDefault) {
        nextTest = nullptr;
        IGF.Builder.CreateCondBr(cond, casePair.second, defaultDest);
      } else {
        nextTest = IGF.createBasicBlock("next-test");
        IGF.Builder.CreateCondBr(cond, casePair.second, nextTest);
        IGF.Builder.emitBlock(nextTest);
        IGF.Builder.SetInsertPoint(nextTest);
      }
    }

    if (nextTest) {
      IGF.Builder.CreateBr(defaultDest);
    }
  }

  if (unreachableDefault) {
    IGF.Builder.emitBlock(defaultDest);
    IGF.Builder.CreateUnreachable();
  }
}

void IRGenSILFunction::visitSwitchValueInst(SwitchValueInst *inst) {
  Explosion value = getLoweredExplosion(inst->getOperand());

  // Map the SIL dest bbs to their LLVM bbs.
  SmallVector<std::pair<SILValue, llvm::BasicBlock*>, 4> dests;
  auto *defaultDest = emitBBMapForSwitchValue(*this, dests, inst);

  emitSwitchValueDispatch(*this, inst->getOperand()->getType(),
                                  value, dests, defaultDest);
}

// Bind an incoming explosion value to an explosion of LLVM phi node(s).
static void addIncomingExplosionToPHINodes(IRGenSILFunction &IGF,
                                           ArrayRef<llvm::Value*> phis,
                                           Explosion &argValue) {
  llvm::BasicBlock *curBB = IGF.Builder.GetInsertBlock();
  unsigned phiIndex = 0;
  while (!argValue.empty())
    cast<llvm::PHINode>(phis[phiIndex++])
      ->addIncoming(argValue.claimNext(), curBB);
  assert(phiIndex == phis.size() && "explosion doesn't match number of phis");
}

// Bind an incoming explosion value to a SILArgument's LLVM phi node(s).
static void addIncomingExplosionToPHINodes(IRGenSILFunction &IGF,
                                           LoweredBB &lbb,
                                           unsigned &phiIndex,
                                           Explosion &argValue) {
  llvm::BasicBlock *curBB = IGF.Builder.GetInsertBlock();
  while (!argValue.empty())
    lbb.phis[phiIndex++]->addIncoming(argValue.claimNext(), curBB);
}

// Bind an incoming address value to a SILArgument's LLVM phi node(s).
static void addIncomingAddressToPHINodes(IRGenSILFunction &IGF,
                                         ArrayRef<llvm::Value*> phis,
                                         Address argValue) {
  llvm::BasicBlock *curBB = IGF.Builder.GetInsertBlock();
  assert(phis.size() == 1 && "more than one phi for address?!");
  cast<llvm::PHINode>(phis[0])->addIncoming(argValue.getAddress(), curBB);
}

// Bind an incoming address value to a SILArgument's LLVM phi node(s).
static void addIncomingAddressToPHINodes(IRGenSILFunction &IGF,
                                         LoweredBB &lbb,
                                         unsigned &phiIndex,
                                         Address argValue) {
  llvm::BasicBlock *curBB = IGF.Builder.GetInsertBlock();
  lbb.phis[phiIndex++]->addIncoming(argValue.getAddress(), curBB);
}

// Add branch arguments to destination phi nodes.
static void addIncomingSILArgumentsToPHINodes(IRGenSILFunction &IGF,
                                              LoweredBB &lbb,
                                              OperandValueArrayRef args) {
  unsigned phiIndex = 0;
  for (SILValue arg : args) {
    if (arg->getType().isAddress()) {
      addIncomingAddressToPHINodes(IGF, lbb, phiIndex,
                                   IGF.getLoweredAddress(arg));
      continue;
    }

    Explosion argValue = IGF.getLoweredExplosion(arg);
    addIncomingExplosionToPHINodes(IGF, lbb, phiIndex, argValue);
  }
}

static llvm::BasicBlock *emitBBMapForSwitchEnum(
    IRGenSILFunction &IGF,
    SmallVectorImpl<std::pair<EnumElementDecl *, llvm::BasicBlock *>> &dests,
    SwitchEnumTermInst inst) {
  for (unsigned i = 0, e = inst.getNumCases(); i < e; ++i) {
    auto casePair = inst.getCase(i);

    // If the destination BB accepts the case argument, set up a waypoint BB so
    // we can feed the values into the argument's PHI node(s). This is not
    // needed if the switch is the only predecessor of the destination BB.
    if (!casePair.second->args_empty() &&
        !isSingleSwitchEnumCaseDest(casePair.second)) {
      dests.push_back({casePair.first,
        llvm::BasicBlock::Create(IGF.IGM.getLLVMContext())});
    }
    else {
      dests.push_back({casePair.first, IGF.getLoweredBB(casePair.second).bb});
    }
  }

  llvm::BasicBlock *defaultDest = nullptr;
  if (inst.hasDefault())
    defaultDest = IGF.getLoweredBB(inst.getDefaultBB()).bb;
  return defaultDest;
}

void IRGenSILFunction::visitSwitchEnumInst(SwitchEnumInst *inst) {
  Explosion value = getLoweredExplosion(inst->getOperand(), &Builder);

  // Map the SIL dest bbs to their LLVM bbs.
  SmallVector<std::pair<EnumElementDecl*, llvm::BasicBlock*>, 4> dests;
  llvm::BasicBlock *defaultDest
    = emitBBMapForSwitchEnum(*this, dests, inst);

  // Emit the dispatch.
  auto &EIS = getEnumImplStrategy(IGM, inst->getOperand()->getType());
  EIS.emitValueSwitch(*this, value, dests, defaultDest);

  // Bind arguments for cases that want them.
  for (unsigned i = 0, e = inst->getNumCases(); i < e; ++i) {
    auto casePair = inst->getCase(i);

    if (isSingleSwitchEnumCaseDest(casePair.second)) {
      // Project the payload at the start of the destination BB and bind the
      // argument to it directly. The destination BB is dominated by the
      // switch, so it is emitted after this point.
      SILBasicBlock *destBB = casePair.second;
      assert(destBB->getNumArguments() == 1 &&
             "switch_enum destination must have a single argument");
      llvm::BasicBlock *origBB = Builder.GetInsertBlock();
      Builder.SetInsertPoint(getLoweredBB(destBB).bb);

      Explosion inValue = getLoweredExplosion(inst->getOperand(), &Builder);
      Explosion projected;
      emitProjectLoadableEnum(*this, inst->getOperand()->getType(),
                               inValue, casePair.first, projected);
      setLoweredExplosion(destBB->getArgument(0), projected);

      Builder.SetInsertPoint(origBB);
      continue;
    }

    if (!casePair.second->args_empty()) {
      auto waypointBB = dests[i].second;
      auto &destLBB = getLoweredBB(casePair.second);

      Builder.emitBlock(waypointBB);

      Explosion inValue = getLoweredExplosion(inst->getOperand(), &Builder);
      Explosion projected;
      emitProjectLoadableEnum(*this, inst->getOperand()->getType(),
                               inValue, casePair.first, projected);

      unsigned phiIndex = 0;
      addIncomingExplosionToPHINodes(*this, destLBB, phiIndex, projected);

      Builder.CreateBr(destLBB.bb);
    }
  }
}

void
IRGenSILFunction::visitSwitchEnumAddrInst(SwitchEnumAddrInst *inst) {
  Address value = getLoweredAddress(inst->getOperand(), &Builder);

  // Map the SIL dest bbs to their LLVM bbs.
  SmallVector<std::pair<EnumElementDecl*, llvm::BasicBlock*>, 4> dests;
  llvm::BasicBlock *defaultDest
    = emitBBMapForSwitchEnum(*this, dests, inst);

  // Emit the dispatch.
  emitSwitchAddressOnlyEnumDispatch(*this, inst->getOperand()->getType(),
                                     value, dests, defaultDest);
}

// FIXME: We could lower select_enum directly to LLVM select in a lot of cases.
// For now, just emit a switch and phi nodes, like a chump.
static llvm::BasicBlock *emitBBMapForSelect(
    IRGenSILFunction &IGF, Explosion &resultPHI,
    SmallVectorImpl<std::pair<EnumElementDecl *, llvm::BasicBlock *>> &BBs,
    llvm::BasicBlock *&defaultBB, SelectEnumOperation inst) {
  auto origBB = IGF.Builder.GetInsertBlock();

  // Set up a continuation BB and phi nodes to receive the result value.
  llvm::BasicBlock *contBB = IGF.createBasicBlock("select_enum");
  IGF.Builder.SetInsertPoint(contBB);

  // Emit an explosion of phi node(s) to receive the value.
  SmallVector<llvm::Value*, 4> phis;
  auto &ti = IGF.getTypeInfo(inst->getType());
  emitPHINodesForType(IGF, inst->getType(), ti,
                      inst.getNumCases() + inst.hasDefault(), phis);
  resultPHI.add(phis);

  IGF.Builder.SetInsertPoint(origBB);

  auto addIncoming = [&](SILValue value) {
    if (value->getType().isAddress()) {
      addIncomingAddressToPHINodes(IGF, resultPHI.getAll(),
                                   IGF.getLoweredAddress(value));
    } else {
      Explosion ex = IGF.getLoweredExplosion(value);
      addIncomingExplosionToPHINodes(IGF, resultPHI.getAll(), ex);
    }
  };

  for (unsigned i = 0, e = inst.getNumCases(); i < e; ++i) {
    auto casePair = inst.getCase(i);

    // Create a basic block destination for this case.
    llvm::BasicBlock *destBB = IGF.createBasicBlock("");
    IGF.Builder.emitBlock(destBB);

    // Feed the corresponding result into the phi nodes.
    addIncoming(casePair.second);

    // Jump immediately to the continuation.
    IGF.Builder.CreateBr(contBB);
    BBs.push_back(std::make_pair(casePair.first, destBB));
  }

  if (inst.hasDefault()) {
    defaultBB = IGF.createBasicBlock("");
    IGF.Builder.emitBlock(defaultBB);

    addIncoming(inst.getDefaultResult());

    IGF.Builder.CreateBr(contBB);
  } else {
    defaultBB = nullptr;
  }

  IGF.Builder.emitBlock(contBB);

  IGF.Builder.SetInsertPoint(origBB);
  return contBB;
}

// Try to map the value of a select_enum directly to an int type with a simple
// cast from the tag value to the result type. Optionally also by adding a
// constant offset.
// This is useful, e.g. for rawValue or hashValue of C-like enums.
static llvm::Value *
mapTriviallyToInt(IRGenSILFunction &IGF, const EnumImplStrategy &EIS, SelectEnumInst *inst) {

  // All cases must be covered
  if (inst->hasDefault())
    return nullptr;

  auto &ti = IGF.getTypeInfo(inst->getType());
  ExplosionSchema schema = ti.getSchema();

  // Check if the select_enum's result is a single integer scalar.
  if (schema.size() != 1)
    return nullptr;

  if (!schema[0].isScalar())
    return nullptr;

  llvm::Type *type = schema[0].getScalarType();
  auto *resultType = dyn_cast<llvm::IntegerType>(type);
  if (!resultType)
    return nullptr;

  // Check if the case values directly map to the tag values, maybe with a
  // constant offset.
  APInt commonOffset;
  bool offsetValid = false;

  for (unsigned i = 0, e = inst->getNumCases(); i < e; ++i) {
    auto casePair = inst->getCase(i);

    auto index = EIS.getDiscriminatorIndex(casePair.first);
    if (!index)
      return nullptr;

    auto *intLit = dyn_cast<IntegerLiteralInst>(casePair.second);
    if (!intLit)
      return nullptr;

    APInt caseValue = intLit->getValue();
    APInt offset = caseValue - index.value();
    if (offsetValid) {
      if (offset != commonOffset)
        return nullptr;
    } else {
      commonOffset = offset;
      offsetValid = true;
    }
  }

  // Ask the enum implementation strategy to extract the enum tag as an integer
  // value.
  Explosion enumValue = IGF.getLoweredExplosion(inst->getEnumOperand());
  llvm::Value *result = EIS.emitExtractDiscriminator(IGF, enumValue);
  if (!result) {
    (void)enumValue.claimAll();
    return nullptr;
  }

  // Cast to the result type.
  result = IGF.Builder.CreateIntCast(result, resultType, false);
  if (commonOffset != 0) {
    // The offset, if any.
    auto *offsetConst = llvm::ConstantInt::get(resultType, commonOffset);
    result = IGF.Builder.CreateAdd(result, offsetConst);
  }
  return result;
}

static LoweredValue getLoweredValueForSelect(IRGenSILFunction &IGF,
                                             Explosion &result,
                                             SelectEnumOperation inst) {
  if (inst->getType().isAddress())
    // FIXME: Loses potentially better alignment info we might have.
    return LoweredValue(Address(
        result.claimNext(), IGF.getTypeInfo(inst->getType()).getStorageType(),
        IGF.getTypeInfo(inst->getType()).getBestKnownAlignment()));
  return LoweredValue(result);
}

static void emitSingleEnumMemberSelectResult(IRGenSILFunction &IGF,
                                             SelectEnumOperation seo,
                                             llvm::Value *isTrue,
                                             Explosion &result) {
  assert((seo.getNumCases() == 1 && seo.hasDefault()) ||
         (seo.getNumCases() == 2 && !seo.hasDefault()));

  // Extract the true values.
  auto trueValue = seo.getCase(0).second;
  SmallVector<llvm::Value*, 4> TrueValues;
  if (trueValue->getType().isAddress()) {
    TrueValues.push_back(IGF.getLoweredAddress(trueValue).getAddress());
  } else {
    Explosion ex = IGF.getLoweredExplosion(trueValue);
    while (!ex.empty())
      TrueValues.push_back(ex.claimNext());
  }

  // Extract the false values.
  auto falseValue =
      seo.hasDefault() ? seo.getDefaultResult() : seo.getCase(1).second;
  SmallVector<llvm::Value*, 4> FalseValues;
  if (falseValue->getType().isAddress()) {
    FalseValues.push_back(IGF.getLoweredAddress(falseValue).getAddress());
  } else {
    Explosion ex = IGF.getLoweredExplosion(falseValue);
    while (!ex.empty())
      FalseValues.push_back(ex.claimNext());
  }

  assert(TrueValues.size() == FalseValues.size() &&
         "explosions didn't produce same element count?");
  for (unsigned i = 0, e = FalseValues.size(); i != e; ++i) {
    auto *TV = TrueValues[i], *FV = FalseValues[i];
    // It is pretty common to select between zero and 1 as the result of the
    // select.  Instead of emitting an obviously dumb select, emit nothing or
    // a zext.
    if (auto *TC = dyn_cast<llvm::ConstantInt>(TV))
      if (auto *FC = dyn_cast<llvm::ConstantInt>(FV))
        if (TC->isOne() && FC->isZero()) {
          result.add(IGF.Builder.CreateZExtOrBitCast(isTrue, TV->getType()));
          continue;
        }

    result.add(IGF.Builder.CreateSelect(isTrue, TV, FalseValues[i]));
  }
}

void IRGenSILFunction::visitSelectEnumInst(SelectEnumInst *inst) {
  auto &EIS = getEnumImplStrategy(IGM, inst->getEnumOperand()->getType());
  auto seo = SelectEnumOperation(inst);
  Explosion result;
  if (llvm::Value *R = mapTriviallyToInt(*this, EIS, inst)) {
    result.add(R);
  } else if ((inst->getNumCases() == 1 && inst->hasDefault()) ||
             (inst->getNumCases() == 2 && !inst->hasDefault())) {
    // If this is testing for one case, do simpler codegen.  This is
    // particularly common when testing optionals.
    Explosion value = getLoweredExplosion(inst->getEnumOperand(), &Builder);
    auto isTrue = EIS.emitValueCaseTest(*this, value, inst->getCase(0).first);
    emitSingleEnumMemberSelectResult(*this, SelectEnumOperation(inst), isTrue,
                                     result);
  } else {
    Explosion value = getLoweredExplosion(inst->getEnumOperand(), &Builder);

    // Map the SIL dest bbs to their LLVM bbs.
    SmallVector<std::pair<EnumElementDecl*, llvm::BasicBlock*>, 4> dests;
    llvm::BasicBlock *defaultDest;
    llvm::BasicBlock *contBB =
        emitBBMapForSelect(*this, result, dests, defaultDest, seo);

    // Emit the dispatch.
    EIS.emitValueSwitch(*this, value, dests, defaultDest);

    // emitBBMapForSelectEnum set up a continuation block and phi nodes to
    // receive the result.
    Builder.SetInsertPoint(contBB);
  }
  setLoweredValue(inst, getLoweredValueForSelect(*this, result, seo));
}

void IRGenSILFunction::visitSelectEnumAddrInst(SelectEnumAddrInst *inst) {
  Address value = getLoweredAddress(inst->getEnumOperand(), &Builder);
  auto seo = SelectEnumOperation(inst);
  Explosion result;

  if ((inst->getNumCases() == 1 && inst->hasDefault()) ||
      (inst->getNumCases() == 2 && !inst->hasDefault())) {
    auto &EIS = getEnumImplStrategy(IGM, inst->getEnumOperand()->getType());
    // If this is testing for one case, do simpler codegen.  This is
    // particularly common when testing optionals.
    const auto &TI = IGM.getTypeInfo(inst->getEnumOperand()->getType());
    auto isTrue = EIS.emitIndirectCaseTest(*this,
                                           inst->getEnumOperand()->getType(),
                                           value, inst->getCase(0).first,
                                           shouldOutlineEnumValueOperation(TI,
                                                                           IGM)
                                           /*noLoad*/);
    emitSingleEnumMemberSelectResult(*this, SelectEnumOperation(inst), isTrue,
                                     result);
  } else {
      // Map the SIL dest bbs to their LLVM bbs.
    SmallVector<std::pair<EnumElementDecl*, llvm::BasicBlock*>, 4> dests;
    llvm::BasicBlock *defaultDest;
    llvm::BasicBlock *contBB =
        emitBBMapForSelect(*this, result, dests, defaultDest, seo);

    // Emit the dispatch.
    emitSwitchAddressOnlyEnumDispatch(*this, inst->getEnumOperand()->getType(),
                                      value, dests, defaultDest);

    // emitBBMapForSelectEnum set up a phi node to receive the result.
    Builder.SetInsertPoint(contBB);
  }

  setLoweredValue(inst, getLoweredValueForSelect(*this, result, seo));
}

void IRGenSILFunction::visitDynamicMethodBranchInst(DynamicMethodBranchInst *i){
  LoweredBB &hasMethodBB = getLoweredBB(i->getHasMethodBB());
  LoweredBB &noMethodBB = getLoweredBB(i->getNoMethodBB());

  // Emit the respondsToSelector: call.
  StringRef selector;
  llvm::SmallString<64> selectorBuffer;
  if (auto fnDecl = dyn_cast<FuncDecl>(i->getMember().getDecl()))
    selector = fnDecl->getObjCSelector().getString(selectorBuffer);
  else if (auto var = dyn_cast<AbstractStorageDecl>(i->getMember().getDecl()))
    selector = var->getObjCGetterSelector().getString(selectorBuffer);
  else
    llvm_unreachable("Unhandled dynamic method branch query");

  llvm::Value *object = getLoweredExplosion(i->getOperand()).claimNext();
  if (object->getType() != IGM.ObjCPtrTy)
    object = Builder.CreateBitCast(object, IGM.ObjCPtrTy);
  llvm::Value *loadSel = emitObjCSelectorRefLoad(selector);

  llvm::Value *respondsToSelector
    = emitObjCSelectorRefLoad("respondsToSelector:");

  llvm::Constant *messenger = IGM.getObjCMsgSendFn();
  llvm::Type *argTys[] = {
    IGM.ObjCPtrTy,
    IGM.Int8PtrTy,
    IGM.Int8PtrTy,
  };
  auto respondsToSelectorTy = llvm::FunctionType::get(IGM.Int1Ty, argTys,
                                                      /*isVarArg*/ false);
  messenger = llvm::ConstantExpr::getBitCast(messenger, IGM.PtrTy);
  llvm::CallInst *call = Builder.CreateCall(
      respondsToSelectorTy, messenger, {object, respondsToSelector, loadSel});
  call->setDoesNotThrow();

  // FIXME: Assume (probably safely) that the hasMethodBB has only us as a
  // predecessor, and cannibalize its bb argument so we can represent is as an
  // ObjCMethod lowered value. This is hella gross but saves us having to
  // implement ObjCMethod-to-Explosion lowering and creating a thunk we don't
  // want.
  assert(std::next(i->getHasMethodBB()->pred_begin())
           == i->getHasMethodBB()->pred_end()
         && "lowering dynamic_method_br with multiple preds for destination "
            "not implemented");
  // Kill the existing lowered value for the bb arg and its phi nodes.
  SILValue methodArg = i->getHasMethodBB()->args_begin()[0];
  Explosion formerLLArg = getLoweredExplosion(methodArg);
  for (llvm::Value *val : formerLLArg.claimAll()) {
    auto phi = cast<llvm::PHINode>(val);
    assert(phi->getNumIncomingValues() == 0 && "phi already used");
    phi->removeFromParent();
    delete phi;
  }
  LoweredValues.erase(methodArg);

  // Replace the lowered value with an ObjCMethod lowering.
  setLoweredObjCMethod(methodArg, i->getMember());

  // Create the branch.
  Builder.CreateCondBr(call, hasMethodBB.bb, noMethodBB.bb);
}

void IRGenSILFunction::visitBranchInst(swift::BranchInst *i) {
  LoweredBB &lbb = getLoweredBB(i->getDestBB());
  addIncomingSILArgumentsToPHINodes(*this, lbb, i->getArgs());
  Builder.CreateBr(lbb.bb);
}

void IRGenSILFunction::visitCondBranchInst(swift::CondBranchInst *i) {
  LoweredBB &trueBB = getLoweredBB(i->getTrueBB());
  LoweredBB &falseBB = getLoweredBB(i->getFalseBB());
  llvm::Value *condValue =
    getLoweredExplosion(i->getCondition(), &Builder).claimNext();

  llvm::MDNode *Weights = nullptr;
  auto TrueBBCount = i->getTrueBBCount();
  auto FalseBBCount = i->getFalseBBCount();
  if (TrueBBCount || FalseBBCount)
    Weights = IGM.createProfileWeights(TrueBBCount ? TrueBBCount.getValue() : 0,
        FalseBBCount ? FalseBBCount.getValue() : 0);

  Builder.CreateCondBr(condValue, trueBB.bb, falseBB.bb, Weights);
}

void IRGenSILFunction::visitRetainValueInst(swift::RetainValueInst *i) {
  assert(!i->getOperand()->getType().isMoveOnly());
  Explosion in = getLoweredExplosion(i->getOperand());
  Explosion out;
  cast<LoadableTypeInfo>(getTypeInfo(i->getOperand()->getType()))
      .copy(*this, in, out, i->isAtomic() ? irgen::Atomicity::Atomic
                                          : irgen::Atomicity::NonAtomic);
  (void)out.claimAll();
}

void IRGenSILFunction::visitRetainValueAddrInst(swift::RetainValueAddrInst *i) {
  SILValue operandValue = i->getOperand();
  assert(!operandValue->getType().isMoveOnly());

  auto objTy = operandValue->getType().getObjectType();
  const TypeInfo &type = getTypeInfo(objTy);
  auto stackAddr = type.allocateStack(*this, objTy, "retain.value.addr.tmp");
  Address src = getLoweredAddress(operandValue);
  type.initializeWithCopy(*this, stackAddr.getAddress(), src,
                          operandValue->getType(), false);
  type.deallocateStack(*this, stackAddr, operandValue->getType());
}

void IRGenSILFunction::visitCopyValueInst(swift::CopyValueInst *i) {
  Explosion in = getLoweredExplosion(i->getOperand());
  Explosion out;
  cast<LoadableTypeInfo>(getTypeInfo(i->getOperand()->getType()))
      .copy(*this, in, out, getDefaultAtomicity());
  setLoweredExplosion(i, out);
}

// TODO: Implement this more generally for arbitrary values. Currently the
// SIL verifier restricts it to single-refcounted-pointer types.
void IRGenSILFunction::visitAutoreleaseValueInst(swift::AutoreleaseValueInst *i)
{
  Explosion in = getLoweredExplosion(i->getOperand());
  auto val = in.claimNext();

  emitObjCAutoreleaseCall(val);
}

void IRGenSILFunction::visitBeginDeallocRefInst(BeginDeallocRefInst *i) {
  Explosion lowered = getLoweredExplosion(i->getReference());
  llvm::Value *ref = *lowered.begin();
  setLoweredExplosion(i, lowered);

  AllocRefInst *ARI = dyn_cast<AllocRefInst>(i->getAllocation());
  if (ARI && StackAllocs.count(ARI)) {
    if (ARI->isBare())
      return;

    // A small peep-hole optimization: If the operand is allocated on stack and
    // there is no "significant" code between the set_deallocating and the final
    // dealloc_ref, the set_deallocating is not required.
    //   %0 = alloc_ref [stack]
    //     ...
    //   set_deallocating %0 // not needed
    //     // code which does not depend on the RC_DEALLOCATING_FLAG flag.
    //   dealloc_ref %0      // stems from the inlined deallocator
    //     ...
    //   dealloc_stack_ref %0
    SILBasicBlock::iterator Iter(i);
    SILBasicBlock::iterator End = i->getParent()->end();
    for (++Iter; Iter != End; ++Iter) {
      SILInstruction *I = &*Iter;
      if (auto *DRI = dyn_cast<DeallocRefInst>(I)) {
        if (DRI->getOperand() == i) {
          // The set_deallocating is followed by a dealloc_ref -> we can ignore
          // it.
          return;
        }
      }
      // Assume that any instruction with side-effects may depend on the
      // RC_DEALLOCATING_FLAG flag.
      if (I->mayHaveSideEffects())
        break;
    }
  }
  emitNativeSetDeallocating(ref);
}

void IRGenSILFunction::visitEndInitLetRefInst(EndInitLetRefInst *i) {
  Explosion v = getLoweredExplosion(i->getOperand());
  setLoweredExplosion(i, v);
}

void IRGenSILFunction::visitReleaseValueInst(swift::ReleaseValueInst *i) {
  auto operand = i->getOperand();
  auto ty = operand->getType();
  Explosion in = getLoweredExplosion(operand);
  cast<LoadableTypeInfo>(getTypeInfo(ty))
      .consume(*this, in, i->isAtomic() ? irgen::Atomicity::Atomic
                                        : irgen::Atomicity::NonAtomic,
               ty);
}

void IRGenSILFunction::visitReleaseValueAddrInst(
    swift::ReleaseValueAddrInst *i) {
  SILValue operandValue = i->getOperand();
  SILType addrTy = operandValue->getType();
  const TypeInfo &addrTI = getTypeInfo(addrTy);
  Address base = getLoweredAddress(operandValue);
  addrTI.destroy(*this, base, addrTy, false /*isOutlined*/);
}

void IRGenSILFunction::visitDestroyValueInst(swift::DestroyValueInst *i) {
  auto operand = i->getOperand();
  auto ty = operand->getType();
  Explosion in = getLoweredExplosion(operand);
  cast<LoadableTypeInfo>(getTypeInfo(ty))
      .consume(*this, in, getDefaultAtomicity(), ty);
}

void IRGenSILFunction::visitStructInst(swift::StructInst *i) {
  Explosion out;
  for (SILValue elt : i->getElements())
    out.add(getLoweredExplosion(elt).claimAll());
  setLoweredExplosion(i, out);
}

void IRGenSILFunction::visitTupleInst(swift::TupleInst *i) {
  Explosion out;
  for (SILValue elt : i->getElements())
    out.add(getLoweredExplosion(elt).claimAll());
  setLoweredExplosion(i, out);
}

void IRGenSILFunction::visitEnumInst(swift::EnumInst *i) {
  Explosion data = (i->hasOperand())
    ? getLoweredExplosion(i->getOperand())
    : Explosion();
  Explosion out;
  emitInjectLoadableEnum(*this, i->getType(), i->getElement(), data, out);
  setLoweredExplosion(i, out);
}

void IRGenSILFunction::visitInitEnumDataAddrInst(swift::InitEnumDataAddrInst *i) {
  Address enumAddr = getLoweredAddress(i->getOperand());
  Address dataAddr = emitProjectEnumAddressForStore(*this,
                                                     i->getOperand()->getType(),
                                                     enumAddr,
                                                     i->getElement());
  setLoweredAddress(i, dataAddr);
}

void IRGenSILFunction::visitUncheckedEnumDataInst(swift::UncheckedEnumDataInst *i) {
  Explosion enumVal = getLoweredExplosion(i->getOperand());
  Explosion data;
  emitProjectLoadableEnum(*this, i->getOperand()->getType(),
                          enumVal, i->getElement(), data);
  setLoweredExplosion(i, data);
}

void IRGenSILFunction::visitUncheckedTakeEnumDataAddrInst(
                                      swift::UncheckedTakeEnumDataAddrInst *i) {
  Address enumAddr = getLoweredAddress(i->getOperand());
  Address dataAddr = emitDestructiveProjectEnumAddressForLoad(*this,
                                                    i->getOperand()->getType(),
                                                    enumAddr,
                                                    i->getElement());
  setLoweredAddress(i, dataAddr);
}

void IRGenSILFunction::visitUncheckedInPlaceEnumDataAddrInst(
                                  swift::UncheckedInPlaceEnumDataAddrInst *i) {
  Address enumAddr = getLoweredAddress(i->getOperand());
  // Since this instruction is only available on types where the projection
  // operation is known to be nondestructive, we can apply the projection
  // unconditionally.
  Address dataAddr = emitDestructiveProjectEnumAddressForLoad(*this,
                                                    i->getOperand()->getType(),
                                                    enumAddr,
                                                    i->getElement());
  setLoweredAddress(i, dataAddr);
}

void IRGenSILFunction::visitUncheckedBorrowEnumDataAddrInst(
                                    swift::UncheckedBorrowEnumDataAddrInst *i) {

  Address enumAddr = getLoweredAddress(i->getEnum());
  Address dataAddr;

  auto enumTy = i->getEnum()->getType();
  // If we know the project operation is nondestructive, then we can do the
  // projection in place without using the scratch space.
  if (!UncheckedEnumDataAddrInstBase::isDestructive(
                                     enumTy.getEnumDecl(),
                                     this->CurSILFn)) {
    dataAddr = emitDestructiveProjectEnumAddressForLoad(*this,
                                                        enumTy, enumAddr,
                                                        i->getElement());
  } else {
    Address scratchAddr = getLoweredAddress(i->getScratch());

    // Otherwise, we need to look at the runtime properties of the type in
    // question. If the type is bitwise-borrowable, the enum layout may use
    // spare bit packing, but we can safely memcpy the representation to the
    // scratch space and mask the spare bits in the scratch space. If the type
    // is not bitwise-borrowable, we never do spare bit packing, so can apply
    // the projection in-place.
    auto &enumTI = getTypeInfo(i->getEnum()->getType());
    auto isBB = enumTI.getIsBitwiseBorrowable(*this, enumTy);
    auto origBlock = Builder.GetInsertBlock();
    auto bbBlock = createBasicBlock("enum.bitwiseBorrowable");
    auto contBlock = createBasicBlock("enum.project");

    Builder.CreateCondBr(isBB, bbBlock, contBlock);

    {
      Builder.emitBlock(bbBlock);
      // Since the payload is bitwise-borrowable, copy the bits to the scratch
      // space.
      Builder.CreateMemCpy(scratchAddr, enumAddr, enumTI.getSize(*this, enumTy));
      Builder.CreateBr(contBlock);
    }

    Builder.emitBlock(contBlock);
    auto bufferPhi = Builder.CreatePHI(enumAddr->getType(), 2);
    bufferPhi->addIncoming(enumAddr.getAddress(), origBlock);
    bufferPhi->addIncoming(scratchAddr.getAddress(), bbBlock);

    auto bufferAddr = enumTI.getAddressForPointer(bufferPhi);
    dataAddr = emitDestructiveProjectEnumAddressForLoad(*this,
                                                        enumTy, bufferAddr,
                                                        i->getElement());
  }

  setLoweredAddress(i, dataAddr);
}


void IRGenSILFunction::visitInjectEnumAddrInst(swift::InjectEnumAddrInst *i) {
  Address enumAddr = getLoweredAddress(i->getOperand());
  emitStoreEnumTagToAddress(*this, i->getOperand()->getType(),
                             enumAddr, i->getElement());
}

void IRGenSILFunction::visitTupleExtractInst(swift::TupleExtractInst *i) {
  Explosion fullTuple = getLoweredExplosion(i->getOperand());
  Explosion output;
  SILType baseType = i->getOperand()->getType();

  projectTupleElementFromExplosion(*this,
                                   baseType,
                                   fullTuple,
                                   i->getFieldIndex(),
                                   output);
  (void)fullTuple.claimAll();
  setLoweredExplosion(i, output);
}

void IRGenSILFunction::visitTupleElementAddrInst(swift::TupleElementAddrInst *i)
{
  Address base = getLoweredAddress(i->getOperand());
  SILType baseType = i->getOperand()->getType();

  Address field = projectTupleElementAddress(*this, base, baseType,
                                             i->getFieldIndex());
  setLoweredAddress(i, field);
}

void IRGenSILFunction::visitStructExtractInst(swift::StructExtractInst *i) {
  Explosion operand = getLoweredExplosion(i->getOperand());
  Explosion lowered;
  SILType baseType = i->getOperand()->getType();

  projectPhysicalStructMemberFromExplosion(*this,
                                           baseType,
                                           operand,
                                           i->getField(),
                                           lowered);

  (void)operand.claimAll();
  setLoweredExplosion(i, lowered);
}

void IRGenSILFunction::visitStructElementAddrInst(
                                              swift::StructElementAddrInst *i) {
  Address base = getLoweredAddress(i->getOperand());
  SILType baseType = i->getOperand()->getType();

  Address field = projectPhysicalStructMemberAddress(*this, base, baseType,
                                                     i->getField());
  setLoweredAddress(i, field);
}

void IRGenSILFunction::visitVectorBaseAddrInst(VectorBaseAddrInst *i) {
  auto addr = getLoweredAddress(i->getVector());
  auto &ti = getTypeInfo(i->getType());
  auto result = Builder.CreateElementBitCast(addr, ti.getStorageType());
  setLoweredAddress(i, result);
}

void IRGenSILFunction::visitRefElementAddrInst(swift::RefElementAddrInst *i) {
  Explosion base = getLoweredExplosion(i->getOperand());
  llvm::Value *value = base.claimNext();

  SILType baseTy = i->getOperand()->getType();
  Address field = projectPhysicalClassMemberAddress(*this, value, baseTy,
                                                    i->getType(), i->getField())
                      .getAddress();
  setLoweredAddress(i, field);
}

void IRGenSILFunction::visitRefTailAddrInst(RefTailAddrInst *i) {
  SILValue Ref = i->getOperand();
  llvm::Value *RefValue = getLoweredExplosion(Ref).claimNext();

  Address TailAddr = emitTailProjection(*this, RefValue, Ref->getType(),
                                        i->getTailType());
  setLoweredAddress(i, TailAddr);
}

static bool isInvariantAddress(SILValue v) {
  // Debug reconstruction blocks have standalone block arguments with no
  // predecessors, which confuses the access path walker.
  if (v->getParentBlock()->isDebugReconstructionBlock())
    return false;

  SILValue accessedAddress = getTypedAccessAddress(v);
  if (auto *ptrRoot = dyn_cast<PointerToAddressInst>(accessedAddress)) {
    return ptrRoot->isInvariant();
  }
  // TODO: We could be more aggressive about considering addresses based on
  // `let` variables as invariant when the type of the address is known not to
  // have any shareably-mutable interior storage (in other words, no weak refs,
  // atomics, etc.). However, this currently miscompiles some programs.
  // if (accessedAddress->getType().isAddress() && isLetAddress(accessedAddress)) {
  //  return true;
  // }
  return false;
}

void IRGenSILFunction::visitLoadInst(swift::LoadInst *i) {
  Explosion lowered;
  Address source = getLoweredAddress(i->getOperand());
  SILType objType = i->getType().getObjectType();
  const auto &typeInfo = cast<LoadableTypeInfo>(getTypeInfo(objType));

  switch (i->getOwnershipQualifier()) {
  case LoadOwnershipQualifier::Unqualified:
  case LoadOwnershipQualifier::Trivial:
  case LoadOwnershipQualifier::Take:
    typeInfo.loadAsTake(*this, source, lowered);
    break;
  case LoadOwnershipQualifier::Copy:
    typeInfo.loadAsCopy(*this, source, lowered);
    break;
  }

  if (isInvariantAddress(i->getOperand())) {
    // It'd be better to push this down into `loadAs` methods, perhaps...
    for (auto value : lowered.getAll())
      if (auto load = dyn_cast<llvm::LoadInst>(value))
        setInvariantLoad(load);
  }
  setLoweredExplosion(i, lowered);
}
static Address isSafeForMemCpyPeephole(const TypeInfo &TI, SILArgument *arg,
                                       Explosion &argSrc, AllocStackInst *dst,
                                       Address storeDst,
                                       StoreInst *store,
                                       llvm::Instruction * &insertPt) {
  if (!arg || !dst)
    return Address();

  // Store of function argument.
  if (store->getParent() != store->getFunction()->getEntryBlock())
    return Address();

  auto explosionSize = TI.getSchema().size();
  if (argSrc.size() < 1 || explosionSize < 4)
    return Address();

  auto *load = dyn_cast<llvm::LoadInst>(*argSrc.begin());
  if (!load)
    return Address();

  auto *gep = dyn_cast<llvm::GetElementPtrInst>(load->getPointerOperand());
  if (!gep)
    return Address();

  auto *alloca = dyn_cast<llvm::AllocaInst>(getUnderlyingObject(gep));
  if (!alloca)
    return Address();

  // Check all the other loads.
  for (size_t i = 1, e = explosionSize; i != e; ++i) {
    auto *load = dyn_cast<llvm::LoadInst>(*(argSrc.begin() + i));
    if (!load)
      return Address();
    auto *alloca2 = dyn_cast<llvm::AllocaInst>(
        getUnderlyingObject(load->getPointerOperand()));
    if (!alloca2 || alloca2 != alloca)
      return Address();
  }

  auto *dstAlloca = dyn_cast<llvm::AllocaInst>(storeDst.getAddress());
  if (!dstAlloca)
    return Address();

  // Move the lifetime.begin above the load instruction (where we eventually
  // will insert the memcpy.
  llvm::Instruction *lifetimeBegin = nullptr;
  for (const auto &use : dstAlloca->uses()) {
    auto *begin = dyn_cast<llvm::LifetimeIntrinsic>(use.getUser());
    if (!begin)
      continue;
    if (begin->getParent() != alloca->getParent())
      continue;
    if (begin->getIntrinsicID() != llvm::Intrinsic::lifetime_start)
      continue;

    if (lifetimeBegin) {
      // Seen a second lifetime.begin in the entry block.
      lifetimeBegin = nullptr;
      break;
    }
    lifetimeBegin = begin;
  }

  if (!lifetimeBegin) {
    return Address();
  }

  lifetimeBegin->moveBefore(load->getIterator());

  // Set insertPt to the first load such that we are within the lifetime of the
  // alloca marked by the lifetime intrinsic.
  insertPt = load;

  return TI.getAddressForPointer(alloca);
}

static Address canForwardIndirectResultAlloca(const TypeInfo &TI,
                                              StoreInst *store,
                                              Explosion &argSrc,
                                              llvm::Instruction * &insertPt) {
  // Check that the store stores the result of and apply instruction immediately
  // preceeding the store.
  auto *apply = dyn_cast<ApplyInst>(store->getSrc());
  auto *allocStack = dyn_cast<AllocStackInst>(store->getDest());
  if (!apply || !allocStack || apply->getParent() != store->getParent() ||
      std::next(apply->getIterator()) != store->getIterator())
    return Address();

  auto explosionSize = TI.getSchema().size();
  if (argSrc.size() < 1 || explosionSize < 4)
    return Address();

  auto *load = dyn_cast<llvm::LoadInst>(*argSrc.begin());
  if (!load)
    return Address();
  auto *gep = dyn_cast<llvm::GetElementPtrInst>(load->getPointerOperand());
  if (!gep)
    return Address();

  auto *alloca = dyn_cast<llvm::AllocaInst>(getUnderlyingObject(gep));
  if (!alloca)
    return Address();

  // Check all the other loads.
  for (size_t i = 1, e = explosionSize; i != e; ++i) {
    auto *load = dyn_cast<llvm::LoadInst>(*(argSrc.begin() + i));
    if (!load)
      return Address();
    auto *alloca2 = dyn_cast<llvm::AllocaInst>(
        getUnderlyingObject(load->getPointerOperand()));
    if (!alloca2 || alloca2 != alloca)
      return Address();
  }

  // Set insertPt to the first load such that we are within the lifetime of the
  // alloca marked by the lifetime intrinsic.
  insertPt = load;

  return TI.getAddressForPointer(alloca);
}

void IRGenSILFunction::visitStoreInst(swift::StoreInst *i) {
  Explosion source = getLoweredExplosion(i->getSrc());
  Address dest = getLoweredAddress(i->getDest());
  SILType objType = i->getSrc()->getType().getObjectType();
  const auto &typeInfo = cast<LoadableTypeInfo>(getTypeInfo(objType));

  llvm::Instruction *insertPt = nullptr;
  auto forwardAddr = canForwardIndirectResultAlloca(typeInfo, i, source,
                                                    insertPt);
  if (forwardAddr.isValid()) {
    const auto &addrTI = getTypeInfo(i->getDest()->getType());
    // Set the insert point to the first load instruction. We need to be with
    // the lifetime of the alloca.
    IRBuilder::SavedInsertionPointRAII insertRAII(this->Builder, insertPt);
    ArtificialLocation Loc(getDebugScope(), IGM.DebugInfo.get(), Builder);
    addrTI.initializeWithTake(*this, dest, forwardAddr, i->getDest()->getType(),
                              false, /*zeroizeIfSensitive=*/ true);
    (void)source.claimAll();
    return;
  }

  // See if we can forward a load from an alloca we have created for the purpose
  // of argument coercion.
  auto argSrc = dyn_cast<SILArgument>(i->getSrc());
  auto stackDst = dyn_cast<AllocStackInst>(i->getDest());
  const auto &addrTI = getTypeInfo(i->getDest()->getType());
  insertPt = nullptr;

  auto srcAddr = isSafeForMemCpyPeephole(addrTI, argSrc, source, stackDst, dest,
                                         i, insertPt);
  if (srcAddr.isValid() &&
      (i->getOwnershipQualifier() == StoreOwnershipQualifier::Trivial ||
       i->getOwnershipQualifier() == StoreOwnershipQualifier::Unqualified)) {
    IRBuilder::SavedInsertionPointRAII insertRAII(this->Builder, insertPt);
    ArtificialLocation Loc(getDebugScope(), IGM.DebugInfo.get(), Builder);
    addrTI.initializeWithTake(*this, dest, srcAddr, i->getDest()->getType(),
                              false, /*zeroizeIfSensitive*/true);
    (void)source.claimAll();
    return;
  }

  switch (i->getOwnershipQualifier()) {
  case StoreOwnershipQualifier::Unqualified:
  case StoreOwnershipQualifier::Init:
  case StoreOwnershipQualifier::Trivial:
    typeInfo.initialize(*this, source, dest, false);
    break;
  case StoreOwnershipQualifier::Assign:
    typeInfo.assign(*this, source, dest, false, objType);
    break;
  }
}

/// Emit the artificial error result argument.
void IRGenSILFunction::emitErrorResultVar(CanSILFunctionType FnTy,
                                          SILResultInfo ErrorInfo,
                                          DebugValueInst *DbgValue) {
  // We don't need a shadow error variable for debugging on ABI's that return
  // swifterror in a register.
  if (IGM.ShouldUseSwiftError)
    return;
  // The shadow variable describes the thrown value as two dereferences of the
  // error result slot, which is only correct for an 'any Error' pointer. A
  // typed error is never stored behind that pointer, so don't describe one.
  SILFunctionConventions fnConv(FnTy, IGM.silConv);
  if (fnConv.isTypedError())
    return;
  auto ErrorResultSlot = getCalleeErrorResultSlot(
      fnConv.getSILType(ErrorInfo, IGM.getMaximalTypeExpansionContext()),
      fnConv.isTypedError());
  auto Var = DbgValue->getVarInfo();
  assert(Var && "error result without debug info");
  auto Storage =
      emitShadowCopyIfNeeded(ErrorResultSlot.getAddress(), nullptr, *Var, false,
                             false /*was move*/, &Var->DIExpr);
  if (!IGM.DebugInfo)
    return;
  // The error result slot is an alloca storing a pointer to the error.
  // We need two layers of indirection.
  // The VarInfo initially has an empty DIExpr and undef value, so we need
  // to recreate the whole DIExpr.
  Var->DIExpr.prependElements(
      {SILDIExprElement::createOperator(SILDIExprOperator::Dereference),
       SILDIExprElement::createOperator(SILDIExprOperator::Dereference)});
  auto DbgTy = DebugTypeInfo::getErrorResult(
      ErrorInfo.getReturnValueType(IGM.getSILModule(), FnTy,
                                   IGM.getMaximalTypeExpansionContext()),IGM);
  IGM.DebugInfo->emitVariableDeclaration(Builder, Storage, DbgTy, *Var,
                                         /*InCoroContext=*/false, ArtificialValue);
}

/// Determine whether the debug-info-carrying instruction \c i belongs to an
/// async function and thus may get allocated in the coroutine context. These
/// variables need to be marked with the Coro flag, so LLVM's CoroSplit pass can
/// recognize them.
static bool InCoroContext(SILFunction &f, const SILDebugScope *varScope) {
  return f.isAsync() && !varScope->InlinedCallSite;
}

/// Salvage an LLVM instruction emitted within a debug reconstruction block.
/// Most instructions are handled by llvm::salvageDebugInfo which encodes
/// their effects into the DWARF expression, but some instructions, such as
/// loads, need a special case.
static void salvageDebugReconstructionInst(llvm::Instruction *I) {
  if (auto *LI = dyn_cast<llvm::LoadInst>(I)) {
    llvm::SmallVector<llvm::DbgVariableRecord *, 2> DbgRecords;
    llvm::findDbgUsers(LI, DbgRecords);
    llvm::Value *Addr = LI->getPointerOperand();
    for (llvm::DbgVariableRecord *DVR : DbgRecords) {
      // Insert DW_OP_deref after each arg that references the load.
      // This loop works the same way as llvm::salvageDebugInfoForDbgValues.
      // It iterates over the inputs (`locations`) of the debug record (although
      // there usually is only one), and when the input is this load instruction,
      // the DIExpression is updated to add a deref to all uses.
      auto locations = DVR->location_ops();
      llvm::DIExpression *expr = DVR->getExpression();
      auto locationIterator = find(locations, LI);
      while (locationIterator != locations.end()) {
        unsigned locationNo = std::distance(locations.begin(), locationIterator);
        expr = llvm::DIExpression::appendOpsToArg(expr,
                                                  {llvm::dwarf::DW_OP_deref}, locationNo);
        locationIterator = std::find(std::next(locationIterator), locations.end(), LI);
      }
      DVR->replaceVariableLocationOp(LI, Addr);
      DVR->setExpression(expr);
    }
    return;
  }
  llvm::salvageDebugInfo(*I);
}

void IRGenSILFunction::visitDebugValueInst(DebugValueInst *i) {
  auto *DebugBB = i->getDebugReconstructionBlock();
  // If there is a debug reconstruction block, the debug_value operand isn't
  // the value of the variable.
  SILValue SILVal = DebugBB ? SILValue() : i->getSingleOperand();
  auto VarInfo = i->getCompleteVarInfo();
  if (VarInfo.Scope->getInlinedFunction()->isTransparent())
    return;

  if (SILVal && isa<SILUndef>(SILVal) && VarInfo.isErrorVariable()) {
    // We cannot track the location of inlined error arguments because it has no
    // representation in SIL.
    if (!SILVal->getType().isAddress() && !VarInfo.Scope->InlinedCallSite) {
      auto funcTy = CurSILFn->getLoweredFunctionType();
      emitErrorResultVar(funcTy, funcTy->getErrorResult(), i);
    }

    // If we were not moved return early. If this SILUndef was moved, then we
    // need to let it through so we can ensure the debug info invalidated.
    if (!i->usesMoveableValueDebugInfo())
      return;
  }
  bool IsInCoro = InCoroContext(*CurSILFn, VarInfo.Scope);

  bool IsAnonymous = false;
  VarInfo.Name = getVarName(i, IsAnonymous);
  DebugTypeInfo DbgTy;
  SILType SILTy = *VarInfo.Type;

  auto RealTy = SILTy.getASTType();
  VarDecl *VD = i->getDecl();
  if (!VD) {
    // The source location of a DebugValueInst inserted by the SIL optimizer is
    // not necessarily the VarDecl, as it can be the source location of the
    // update point this DebugValueInst represents.
    VD = VarInfo.getDecl();
  }
  // Figure out the debug variable type
  if (VD) {
    DbgTy = DebugTypeInfo::getLocalVariable(VD, RealTy, getTypeInfo(SILTy),
                                            IGM);
  } else if (!SILTy.hasArchetype() && !VarInfo.Name.empty()) {
    // Handle the cases that read from a SIL file
    DbgTy = DebugTypeInfo::getFromTypeInfo(RealTy, getTypeInfo(SILTy), IGM);
  } else
    return;

  // Put the value into a shadow-copy stack slot at -Onone.
  llvm::SmallVector<llvm::Value *, 8> Copy;
  llvm::SmallVector<llvm::Instruction *, 4> DebugBBInsts;
  if (DebugBB) {
    // Debug basic blocks should not exist at -Onone. They don't support
    // shadow copies or async lifetime extension.
    auto *BB = Builder.GetInsertBlock();
    auto InsertPt = Builder.GetInsertPoint();
    // Record the state of the builder, to cleanup later.
    llvm::Instruction *LastBefore =
        (InsertPt == BB->begin()) ? nullptr : &*std::prev(InsertPt);

    // Visiting debug BB instructions may cache type metadata. Those LLVM
    // instructions will be erased right after, which could leave dangling
    // pointers in the cache. Use a ConditionalDominanceScope so that any cache
    // entries added during the emission are cleaned up.
    ConditionalDominanceScope condScope(*this);

    // Bind each block argument to its operand.
    auto Operands = i->getAllOperands();
    assert(DebugBB->getNumArguments() == Operands.size() &&
           "debug block arguments must match the operands");
    for (auto Idx : indices(DebugBB->getArguments())) {
      SILValue operand = Operands[Idx].get();
      SILArgument *blockArg = DebugBB->getArgument(Idx);
      if (operand->getType().isAddress()) {
        setLoweredAddress(blockArg, getLoweredAddress(operand));
      } else {
        Explosion e = getLoweredExplosion(operand);
        setLoweredExplosion(blockArg, e);
      }
    }
    // Emit all instructions inline, except the return.
    for (auto &BBInst : *DebugBB) {
      if (isa<TermInst>(&BBInst))
        break;
      this->visit(&BBInst);
    }
    auto *RI = cast<ReturnInst>(DebugBB->getTerminator());
    SILValue ResultVal = RI->getOperand();
    // Set Copy to the value being returned by the debug block.
    if (ResultVal->getType().isAddress()) {
      Copy.emplace_back(getLoweredAddress(ResultVal).getAddress());
    } else {
      Explosion e = getLoweredExplosion(ResultVal);
      auto vals = e.claimAll();
      Copy.append(vals.begin(), vals.end());
    }

    // Collect LLVM instructions emitted by the debug BB so we can salvage and
    // erase them after the debug record is emitted.
    assert(BB == Builder.GetInsertBlock() &&
           InsertPt == Builder.GetInsertPoint() &&
           "DebugBB content must not affect control flow!");
    auto Start =
        LastBefore ? std::next(LastBefore->getIterator()) : BB->begin();
    for (auto It = Start; It != InsertPt; ++It)
      DebugBBInsts.push_back(&*It);
  } else if (getLoweredValue(SILVal).isBoxWithAddress()) {
    // Special case for debug_values cloned from an alloc_box: Use the
    // project_box address rather than the actual box.
    auto &TI = getTypeInfo(SILVal->getType());
    auto Addr = getLoweredValue(SILVal).getAddressOfBox();
    auto *Storage = Addr.getAddress();

    VarInfo.DIExpr.prependElements(
        {SILDIExprElement::createOperator(SILDIExprOperator::Dereference)});

    Copy.emplace_back(emitShadowCopyIfNeeded(
        Storage, TI.getStorageType(), VarInfo, IsAnonymous,
        i->usesMoveableValueDebugInfo(), &VarInfo.DIExpr));
  } else if (SILVal->getType().isAddress()) {
    auto &TI = getTypeInfo(SILVal->getType());
    auto Addr = getLoweredAddress(SILVal);
    auto *Storage = Addr.getAddress();

    Copy.emplace_back(emitShadowCopyIfNeeded(
        Storage, TI.getStorageType(), VarInfo, IsAnonymous,
        i->usesMoveableValueDebugInfo(), &VarInfo.DIExpr));
  } else {
    emitShadowCopyIfNeeded(SILVal, VarInfo, IsAnonymous,
                           i->usesMoveableValueDebugInfo(), Copy,
                           &VarInfo.DIExpr);
  }

  bindArchetypes(DbgTy.getType());
  if (!IGM.DebugInfo)
    return;

  emitDebugVariableDeclaration(
      Copy, DbgTy, SILTy, VarInfo, IsInCoro,
      AddrDbgInstrKind(i->usesMoveableValueDebugInfo()));

  // Erase any LLVM instructions emitted by the debug BB. They were only needed
  // to produce the dbg intrinsic; salvage converts references into DWARF exprs.
  for (auto *I : llvm::reverse(DebugBBInsts)) {
    salvageDebugReconstructionInst(I);
    I->eraseFromParent();
  }
}

void IRGenSILFunction::visitDebugStepInst(DebugStepInst *i) {
  // Unfortunately there is no LLVM-equivalent of a debug_step instruction.
  // Also LLVM doesn't provide a plain NOP instruction.
  // Therefore we have to solve this with inline assembly.
  // Strictly speaking, this is not architecture independent. But there are
  // probably few assembly languages which don't use "nop" for nop instructions.
  auto *AsmFnTy = llvm::FunctionType::get(IGM.VoidTy, {}, false);
  auto *InlineAsm = llvm::InlineAsm::get(AsmFnTy, "nop", "", true);
  Builder.CreateAsmCall(InlineAsm, {});
}

void IRGenSILFunction::visitFixLifetimeInst(swift::FixLifetimeInst *i) {
  if (i->getOperand()->getType().isAddress()) {
    // Just pass in the address to fix lifetime if we have one. We will not do
    // anything to it so nothing bad should happen.
    emitFixLifetime(getLoweredAddress(i->getOperand()).getAddress());
    return;
  }

  // Handle objects.
  Explosion in = getLoweredExplosion(i->getOperand());
  cast<LoadableTypeInfo>(getTypeInfo(i->getOperand()->getType()))
    .fixLifetime(*this, in);
}

void IRGenSILFunction::visitMarkDependenceInst(swift::MarkDependenceInst *i) {
  // Dependency-marking is purely for SIL.  Just forward the input as
  // the result.

  SILValue value = i->getValue();
  if (value->getType().isAddress()) {
    setLoweredAddress(i, getLoweredAddress(value));
  } else {
    Explosion temp = getLoweredExplosion(value);
    setLoweredExplosion(i, temp);
  }
}

void IRGenSILFunction::
visitMarkDependenceAddrInst(swift::MarkDependenceAddrInst *i) {
  // Dependency-marking is purely for SIL. No result.
}

void IRGenSILFunction::visitCopyBlockInst(CopyBlockInst *i) {
  Explosion lowered = getLoweredExplosion(i->getOperand());
  llvm::Value *block = lowered.claimNext();

  // Copying a global block produces the same block, so skip the copy.
  if (!(isa<InitBlockStorageHeaderInst>(i->getOperand()) &&
        isa<llvm::Constant>(block)))
    block = emitBlockCopyCall(block);

  Explosion result;
  result.add(block);
  setLoweredExplosion(i, result);
}

void IRGenSILFunction::visitImplicitActorToOpaqueIsolationCastInst(
    ImplicitActorToOpaqueIsolationCastInst *i) {
  auto lowered = getLoweredExplosion(i->getOperand());
  // Reinterpret the implicit-actor words as the opaque isolation value,
  // clearing the tag bits on the actor word. Match the result type's schema
  // element types (the `(any Actor)?` enum now carries its words as `ptr`).
  auto &resultTI = cast<LoadableTypeInfo>(getTypeInfo(i->getType()));
  ExplosionSchema schema;
  resultTI.getSchema(schema);
  assert(schema.size() == 2 && schema.begin()[0].isScalar() &&
         schema.begin()[1].isScalar() &&
         "opaque isolation should be two scalars");
  auto *word1 = lowered.claimNext();
  auto *word2 = clearImplicitIsolatedActorBits(*this, lowered.claimNext());
  Explosion result;
  result.add(
      Builder.CreateBitOrPointerCast(word1, schema.begin()[0].getScalarType()));
  result.add(
      Builder.CreateBitOrPointerCast(word2, schema.begin()[1].getScalarType()));
  setLoweredExplosion(i, result);
}

void IRGenSILFunction::visitStrongRetainInst(swift::StrongRetainInst *i) {
  Explosion lowered = getLoweredExplosion(i->getOperand());
  auto &ti = cast<ReferenceTypeInfo>(getTypeInfo(i->getOperand()->getType()));
  ti.strongRetain(*this, lowered, i->isAtomic() ? irgen::Atomicity::Atomic
                                                : irgen::Atomicity::NonAtomic);
}

void IRGenSILFunction::visitStrongReleaseInst(swift::StrongReleaseInst *i) {
  Explosion lowered = getLoweredExplosion(i->getOperand());
  auto &ti = cast<ReferenceTypeInfo>(getTypeInfo(i->getOperand()->getType()));
  ti.strongRelease(*this, lowered, i->isAtomic() ? irgen::Atomicity::Atomic
                                                 : irgen::Atomicity::NonAtomic);
}

/// Given a SILType which is a ReferenceStorageType, return the type
/// info for the underlying reference type.
static const ReferenceTypeInfo &getReferentTypeInfo(IRGenFunction &IGF,
                                                    SILType silType) {
  auto type = silType.castTo<ReferenceStorageType>().getReferentType();
  if (auto ty = type->getOptionalObjectType())
    type = ty->getCanonicalType();
  return cast<ReferenceTypeInfo>(IGF.getTypeInfoForLowered(type));
}

/// Reinterpret a reference-storage explosion as its loaded referent. The two
/// share their bit patterns word-for-word, but the referent's lowering may use
/// different element types (e.g. an optional reference whose enum now carries
/// its pointers as `ptr` rather than integer words). Cast each word to the
/// referent's schema type; if the shapes don't line up, forward unchanged.
static Explosion coerceReferenceStorageResult(IRGenSILFunction &IGF,
                                              SILType resultTy,
                                              Explosion &storage) {
  auto &resultTI = cast<LoadableTypeInfo>(IGF.getTypeInfo(resultTy));
  ExplosionSchema schema;
  resultTI.getSchema(schema);

  auto values = storage.claimAll();
  Explosion result;
  if (values.size() != schema.size()) {
    // Shapes differ; forward the words unchanged.
    for (auto *value : values)
      result.add(value);
    return result;
  }

  unsigned idx = 0;
  for (auto &elt : schema) {
    llvm::Value *value = values[idx++];
    if (elt.isScalar() && value->getType() != elt.getScalarType())
      value = IGF.Builder.CreateBitOrPointerCast(value, elt.getScalarType());
    result.add(value);
  }
  return result;
}

void IRGenSILFunction::visitStrongCopyWeakValueInst(
    swift::StrongCopyWeakValueInst *i) {
  llvm::report_fatal_error(
      "strong_copy_weak_value not lowered by AddressLowering!?");
}

void IRGenSILFunction::visitWeakCopyValueInst(swift::WeakCopyValueInst *i) {
  llvm::report_fatal_error("weak_copy_value not lowered by AddressLowering!?");
}

void IRGenSILFunction::visitUnownedCopyValueInst(
    swift::UnownedCopyValueInst *i) {
  llvm::report_fatal_error(
      "unowned_copy_value not lowered by AddressLowering!?");
}

void IRGenSILFunction::visitMakeBorrowInst(MakeBorrowInst *i) {
  auto borrowTy = i->getType();
  Explosion borrow;
  Explosion referent = getLoweredExplosion(i->getOperand());

  emitMakeBorrow(*this, borrowTy, referent, borrow);

  setLoweredExplosion(i, borrow);
}

void IRGenSILFunction::visitMakeAddrBorrowInst(MakeAddrBorrowInst *i) {
  auto borrowTy = i->getType();
  Explosion borrow;
  Address referent = getLoweredAddress(i->getOperand());

  emitMakeBorrowFromAddress(*this, borrowTy, referent, borrow);

  setLoweredExplosion(i, borrow);
}

void IRGenSILFunction::visitInitBorrowAddrInst(InitBorrowAddrInst *i) {
  auto borrowTy = i->getDest()->getType();
  Address destBorrow = getLoweredAddress(i->getDest());
  Address srcReferent = getLoweredAddress(i->getReferent());

  emitInitBorrowAtAddress(*this, borrowTy, destBorrow, srcReferent);
}

void IRGenSILFunction::visitDereferenceBorrowInst(DereferenceBorrowInst *i) {
  auto borrowTy = i->getOperand()->getType();
  Explosion referent;
  Explosion borrow = getLoweredExplosion(i->getOperand());

  emitDereferenceBorrow(*this, borrowTy, borrow, referent);

  setLoweredExplosion(i, referent);
}

void
IRGenSILFunction::visitDereferenceAddrBorrowInst(DereferenceAddrBorrowInst *i) {
  auto borrowTy = i->getOperand()->getType();
  Explosion borrow = getLoweredExplosion(i->getOperand());

  Address referent = emitDereferenceBorrowToAddress(*this, borrowTy, borrow);

  setLoweredAddress(i, referent);
}

void
IRGenSILFunction::visitDereferenceBorrowAddrInst(DereferenceBorrowAddrInst *i) {
  auto borrowTy = i->getOperand()->getType();
  Address borrow = getLoweredAddress(i->getOperand());

  Address referent = emitDereferenceBorrowAtAddress(*this, borrowTy, borrow);

  setLoweredAddress(i, referent);
}

#define NEVER_LOADABLE_CHECKED_REF_STORAGE(Name, name, ...) \
  void IRGenSILFunction::visitLoad##Name##Inst(swift::Load##Name##Inst *i) { \
    Address source = getLoweredAddress(i->getOperand()); \
    auto silTy = i->getOperand()->getType(); \
    auto ty = cast<Name##StorageType>(silTy.getASTType()); \
    auto isOptional = bool(ty.getReferentType()->getOptionalObjectType()); \
    auto &ti = getReferentTypeInfo(*this, silTy); \
    Explosion result; \
    if (i->isTake()) { \
      ti.name##TakeStrong(*this, source, result, isOptional); \
    } else { \
      ti.name##LoadStrong(*this, source, result, isOptional); \
    } \
    setLoweredExplosion(i, result); \
  } \
  void IRGenSILFunction::visitStore##Name##Inst(swift::Store##Name##Inst *i) { \
    Explosion source = getLoweredExplosion(i->getSrc()); \
    Address dest = getLoweredAddress(i->getDest()); \
    auto silTy = i->getDest()->getType(); \
    auto ty = cast<Name##StorageType>(silTy.getASTType()); \
    auto isOptional = bool(ty.getReferentType()->getOptionalObjectType()); \
    auto &ti = getReferentTypeInfo(*this, silTy); \
    if (i->isInitializationOfDest()) { \
      ti.name##Init(*this, source, dest, isOptional); \
    } else { \
      ti.name##Assign(*this, source, dest, isOptional); \
    } \
  }
#define ALWAYS_LOADABLE_CHECKED_REF_STORAGE(Name, name, ...)                   \
  void IRGenSILFunction::visitStrongRetain##Name##Inst(                        \
      swift::StrongRetain##Name##Inst *i) {                                    \
    Explosion lowered = getLoweredExplosion(i->getOperand());                  \
    auto &ti = getReferentTypeInfo(*this, i->getOperand()->getType());         \
    ti.strongRetain##Name(*this, lowered,                                      \
                          i->isAtomic() ? irgen::Atomicity::Atomic             \
                                        : irgen::Atomicity::NonAtomic);        \
  }                                                                            \
  void IRGenSILFunction::visit##Name##RetainInst(swift::Name##RetainInst *i) { \
    Explosion lowered = getLoweredExplosion(i->getOperand());                  \
    auto &ti = getReferentTypeInfo(*this, i->getOperand()->getType());         \
    ti.name##Retain(*this, lowered,                                            \
                    i->isAtomic() ? irgen::Atomicity::Atomic                   \
                                  : irgen::Atomicity::NonAtomic);              \
  }                                                                            \
  void IRGenSILFunction::visit##Name##ReleaseInst(                             \
      swift::Name##ReleaseInst *i) {                                           \
    Explosion lowered = getLoweredExplosion(i->getOperand());                  \
    auto &ti = getReferentTypeInfo(*this, i->getOperand()->getType());         \
    ti.name##Release(*this, lowered,                                           \
                     i->isAtomic() ? irgen::Atomicity::Atomic                  \
                                   : irgen::Atomicity::NonAtomic);             \
  }                                                                            \
  void IRGenSILFunction::visitStrongCopy##Name##ValueInst(                     \
      swift::StrongCopy##Name##ValueInst *i) {                                 \
    Explosion in = getLoweredExplosion(i->getOperand());                       \
    auto silTy = i->getOperand()->getType();                                   \
    auto &ti = getReferentTypeInfo(*this, silTy);                              \
    ti.strongRetain##Name(*this, in, irgen::Atomicity::Atomic);                \
    /* Semantically we are just passing through the input parameter but as a   \
     */                                                                        \
    /* strong reference... at LLVM IR level the reference-storage explosion */ \
    /* and the loaded referent share their bit patterns but may use */         \
    /* different element types (e.g. the referent's enum now carries its */    \
    /* pointers as `ptr`). Coerce each word to the referent's schema type. */  \
    Explosion output = getLoweredExplosion(i->getOperand());                   \
    Explosion coerced =                                                        \
        coerceReferenceStorageResult(*this, i->getType(), output);             \
    setLoweredExplosion(i, coerced);                                           \
  }
#define SOMETIMES_LOADABLE_CHECKED_REF_STORAGE(Name, name, ...) \
  NEVER_LOADABLE_CHECKED_REF_STORAGE(Name, name, "...") \
  ALWAYS_LOADABLE_CHECKED_REF_STORAGE(Name, name, "...")
#define UNCHECKED_REF_STORAGE(Name, name, ...)                                 \
  void IRGenSILFunction::visitStrongCopy##Name##ValueInst(                     \
      swift::StrongCopy##Name##ValueInst *i) {                                 \
    Explosion in = getLoweredExplosion(i->getOperand());                       \
    auto silTy = i->getOperand()->getType();                                   \
    if (i->getType().unwrapOptionalType().canUseExistentialRepresentation(     \
            ExistentialRepresentation::COM)) {                                 \
      auto &ti = cast<LoadableTypeInfo>(getTypeInfo(i->getType()));            \
      Explosion output;                                                        \
      ti.copy(*this, in, output, irgen::Atomicity::Atomic);                    \
      setLoweredExplosion(i, output);                                          \
      return;                                                                  \
    }                                                                          \
    auto &ti = getReferentTypeInfo(*this, silTy);                              \
    /* Since we are unchecked, we just use strong retain here. We do not       \
     * perform any checks */                                                   \
    ti.strongRetain(*this, in, irgen::Atomicity::Atomic);                      \
    /* Semantically we are just passing through the input parameter but as a   \
     */                                                                        \
    /* strong reference... at LLVM IR level the reference-storage explosion */ \
    /* and the loaded referent share their bit patterns but may use */         \
    /* different element types (e.g. the referent's enum now carries its */    \
    /* pointers as `ptr`). Coerce each word to the referent's schema type. */  \
    Explosion output = getLoweredExplosion(i->getOperand());                   \
    Explosion coerced =                                                        \
        coerceReferenceStorageResult(*this, i->getType(), output);             \
    setLoweredExplosion(i, coerced);                                           \
  }
#include "swift/AST/ReferenceStorage.def"
#undef COMMON_CHECKED_REF_STORAGE

static bool hasReferenceSemantics(IRGenSILFunction &IGF,
                                  SILType silType) {
  auto operType = silType.getASTType();
  auto valueType = operType->getOptionalObjectType();
  auto objType = valueType ? valueType : operType;
  return (objType->mayHaveSuperclass() || objType->isClassExistentialType() ||
          objType->is<BuiltinNativeObjectType>() ||
          objType->is<BuiltinBridgeObjectType>() ||
          objType->is<BuiltinImplicitActorType>());
}

static llvm::Value *emitIsUnique(IRGenSILFunction &IGF, SILValue operand,
                                 SourceLoc loc) {
  if (!hasReferenceSemantics(IGF, operand->getType())) {
    IGF.emitTrap("isUnique called for a non-reference", /*EmitUnreachable=*/false);
    return llvm::UndefValue::get(IGF.IGM.Int1Ty);
  }

  auto &operTI = cast<LoadableTypeInfo>(IGF.getTypeInfo(operand->getType()));
  LoadedRef ref =
    operTI.loadRefcountedPtr(IGF, loc, IGF.getLoweredAddress(operand));
  return
    IGF.emitIsUniqueCall(ref.getValue(), ref.getStyle(), loc, ref.isNonNull());
}

void IRGenSILFunction::visitIsUniqueInst(swift::IsUniqueInst *i) {
  llvm::Value *result = emitIsUnique(*this, i->getOperand(),
                                     i->getLoc().getSourceLoc());
  Explosion out;
  out.add(result);
  setLoweredExplosion(i, out);
}

void IRGenSILFunction::visitBeginCOWMutationInst(BeginCOWMutationInst *i) {
  SILValue ref = i->getOperand();
  Explosion bufferEx = getLoweredExplosion(ref);
  llvm::Value *buffer = *bufferEx.begin();
  setLoweredExplosion(i->getBufferResult(), bufferEx);

  Explosion isUnique;
  if (hasReferenceSemantics(*this, ref->getType())) {
    if (i->getUniquenessResult()->use_empty()) {
      // No need to call isUnique if the result is not used.
      isUnique.add(llvm::UndefValue::get(IGM.Int1Ty));
    } else {
      ReferenceCounting style = cast<ReferenceTypeInfo>(
          getTypeInfo(ref->getType())).getReferenceCountingType();
      if (i->isNative())
        style = ReferenceCounting::Native;

      llvm::Value *castBuffer =
        Builder.CreateBitCast(buffer, IGM.getReferenceType(style));

      isUnique.add(emitIsUniqueCall(castBuffer, style, i->getLoc().getSourceLoc(),
                                    /*isNonNull*/ true));
    }
  } else {
    emitTrap("beginCOWMutation called for a non-reference",
             /*EmitUnreachable=*/false);
    isUnique.add(llvm::UndefValue::get(IGM.Int1Ty));
  }
  setLoweredExplosion(i->getUniquenessResult(), isUnique);
}

void IRGenSILFunction::visitEndCOWMutationInst(EndCOWMutationInst *i) {
  Explosion v = getLoweredExplosion(i->getOperand());
  setLoweredExplosion(i, v);
}

void IRGenSILFunction::visitEndCOWMutationAddrInst(EndCOWMutationAddrInst *i) {
  // end_cow_mutation_addr is purely for SIL.
}

void IRGenSILFunction::visitEndFormalScopeInst(EndFormalScopeInst *i) {
  llvm_unreachable("end_formal_scope instruction not removed before IRGen");
}

void IRGenSILFunction::visitDestroyNotEscapedClosureInst(
    swift::DestroyNotEscapedClosureInst *i) {
  // The closure operand is allowed to be an optional closure.
  auto operandType = i->getOperand()->getType();
  if (operandType.getOptionalObjectType())
    operandType = operandType.getOptionalObjectType();

  auto fnType = operandType.getAs<SILFunctionType>();
  assert(fnType->getExtInfo().hasContext() && "Must have a closure operand");
  (void)fnType;

  // This code relies on that an optional<()->()>'s tag fits in the function
  // pointer.
  auto &TI = cast<ReferenceTypeInfo>(getTypeInfo(operandType));
  assert(TI.mayHaveExtraInhabitants(IGM) &&
         "Must have extra inhabitants to be able to handle the optional "
         "closure case");
  (void)TI;

  Explosion closure = getLoweredExplosion(i->getOperand());
  auto context = closure.getAll()[1];
  if (context->getType()->isIntegerTy())
    context = Builder.CreateIntToPtr(context, IGM.RefCountedPtrTy);
  auto result = emitIsEscapingClosureCall(context, i->getLoc().getSourceLoc(),
                                          i->getVerificationType());
  TI.strongRelease(*this, closure, irgen::Atomicity::Atomic);
  Explosion out;
  out.add(result);
  setLoweredExplosion(i, out);
}

void IRGenSILFunction::emitDebugInfoBeforeAllocStack(AllocStackInst *i,
                                                     const TypeInfo &type,
                                                     DebugTypeInfo &DbgTy) {
  auto VarInfo = i->getVarInfo();
  if (!VarInfo ||
      !VarInfo->Scope ||
      VarInfo->Scope->getInlinedFunction()->isTransparent())
    return;

  VarDecl *Decl = i->getDecl();

  SILType SILTy;
  if (auto MaybeSILTy = VarInfo->Type) {
    // If there is auxiliary type info, use it
    SILTy = *MaybeSILTy;
  } else {
    SILTy = i->getType();
  }
  auto RealType = SILTy.getASTType();
  if (Decl) {
    DbgTy = DebugTypeInfo::getLocalVariable(Decl, RealType, type, IGM);
  } else if (i->getFunction()->isBare() && !SILTy.hasArchetype() &&
             !VarInfo->Name.empty()) {
    DbgTy = DebugTypeInfo::getFromTypeInfo(RealType, getTypeInfo(SILTy), IGM);
  } else
    return;

  bindArchetypes(DbgTy.getType());
}

/// Do not instantiate type metadata in here, since this may allocate on-stack
/// packs which will then be cleaned up in the wrong order with respect to the
/// value stack allocation.
void IRGenSILFunction::emitDebugInfoAfterAllocStack(AllocStackInst *i,
                                                    const TypeInfo &type,
                                                    const DebugTypeInfo &DbgTy,
                                                    llvm::Value *addr) {
  auto VarInfo = i->getVarInfo();
  if (!VarInfo ||
      !VarInfo->Scope ||
      VarInfo->Scope->getInlinedFunction()->isTransparent())
    return;

  VarDecl *Decl = i->getDecl();
  auto *DS = VarInfo->Scope;

  // Describe the underlying alloca. This way an llvm.dbg.declare intrinsic
  // is used, which is valid for the entire lifetime of the alloca.
  if (auto *BitCast = dyn_cast<llvm::BitCastInst>(addr)) {
    auto *Op0 = BitCast->getOperand(0);
    if (auto *Alloca = dyn_cast<llvm::AllocaInst>(Op0))
      addr = Alloca;
    else if (auto *CoroAllocaGet = dyn_cast<llvm::IntrinsicInst>(Op0)) {
      if (CoroAllocaGet->getIntrinsicID() == llvm::Intrinsic::coro_alloca_get)
        addr = CoroAllocaGet;
    } else if (auto *call = dyn_cast<llvm::CallInst>(Op0)) {
      addr = call;
      bool isTaskAlloc = isCallToSwiftTaskAlloc(call);
      assert(isTaskAlloc && "expecting call to swift_task_alloc");
      (void)isTaskAlloc;
    }
  }

  bool IsAnonymous = false;
  VarInfo->Name = getVarName(i, IsAnonymous);

  // At this point addr must be an alloca or an undef.
  assert(isa<llvm::AllocaInst>(addr) || isa<llvm::UndefValue>(addr) ||
         isa<llvm::IntrinsicInst>(addr) || isCallToSwiftTaskAlloc(addr) ||
         isCallToMalloc(addr));

  bool IsInCoro = InCoroContext(*CurSILFn, DS);

  // For task alloc (swift_task_alloc), the address is itself behind a pointer,
  // so prepend an extra op_deref.
  if (isCallToSwiftTaskAlloc(addr))
    VarInfo->DIExpr.prependElements(
        {SILDIExprElement::createOperator(SILDIExprOperator::Dereference)});

  if (!IGM.IRGen.Opts.DisableDebuggerShadowCopies &&
      !IGM.IRGen.Opts.shouldOptimize())
    if (auto *Alloca = dyn_cast<llvm::AllocaInst>(addr))
      if (!Alloca->isStaticAlloca()) {
        // Store the address of the dynamic alloca on the stack.
        addr = emitShadowCopy(addr, *VarInfo, IGM.getPointerAlignment(),
                              /*init*/ true, i->usesMoveableValueDebugInfo())
                   .getAddress();
        // This adds a layer of indirection to the debug variable.
        VarInfo->DIExpr.prependElements(
            {SILDIExprElement::createOperator(SILDIExprOperator::Dereference)});
      }

  // Ignore compiler-generated patterns but not optional bindings.
  if (Decl) {
    if (auto *Pattern = Decl->getParentPattern()) {
      if (Pattern->isImplicit() &&
          Pattern->getKind() != PatternKind::OptionalSome)
        return;
    }
  }

  if (DbgTy.getType() && IGM.DebugInfo) {
    SILType SILTy;
    if (auto MaybeSILTy = VarInfo->Type) {
      // If there is auxiliary type info, use it
      SILTy = *MaybeSILTy;
    } else {
      SILTy = i->getType();
    }

    emitDebugVariableDeclaration(
        addr, DbgTy, SILTy, *VarInfo, IsInCoro,
        AddrDbgInstrKind(i->usesMoveableValueDebugInfo()));
  }
}

void IRGenSILFunction::visitAllocStackInst(swift::AllocStackInst *i) {
  const TypeInfo &type = getTypeInfo(i->getElementType());
  // Derive name from SIL location.
  StringRef dbgname;
  VarDecl *Decl = i->getDecl();
# ifndef NDEBUG
  // If this is a DEBUG build, use pretty names for the LLVM IR.
  bool IsAnonymous = false;
  dbgname = getVarName(i, IsAnonymous);
# endif

  DebugTypeInfo DbgTy;
  emitDebugInfoBeforeAllocStack(i, type, DbgTy);

  auto stackAddr = type.allocateStack(*this, i->getElementType(), dbgname,
                                      i->isStackAllocationNested());
  setLoweredStackAddress(i, stackAddr);
  Address addr = stackAddr.getAddress();

  // Generate Debug Info.
  if (!i->getVarInfo())
    return;

  if (Decl) {
    // 'self' in a convenience initializer has dynamic Self type and remains
    // uninitialized until the delegated initializer returns.
    Type Ty = Decl->getTypeInContext()->eraseDynamicSelfType();
    if (Ty->getClassDecl() ||
        Ty->getStructDecl())
      zeroInit(dyn_cast<llvm::AllocaInst>(addr.getAddress()));
  }
  emitDebugInfoAfterAllocStack(i, type, DbgTy, addr.getAddress());
}

void IRGenSILFunction::visitAllocPackInst(swift::AllocPackInst *i) {
  auto addr = allocatePack(*this, i->getPackType());
  setLoweredStackAddress(i, addr);
}

void IRGenSILFunction::visitAllocPackMetadataInst(AllocPackMetadataInst *i) {
  // alloc_pack_metadata is meant to control pack metadata just for the
  // next instruction. As long as we enter these scopes prior to
  // every such instruction, we can just treat this as global state
  // on the IGF.
  packMetadataIsNested = i->isStackAllocationNested();
}

static void
buildTailArrays(IRGenSILFunction &IGF,
                SmallVectorImpl<std::pair<SILType, llvm::Value *>> &TailArrays,
                ArrayRef<SILType> Types, ArrayRef<Operand> Counts) {
  for (unsigned Idx = 0, NumTypes = Types.size(); Idx < NumTypes; ++Idx) {
    Explosion ElemCount = IGF.getLoweredExplosion(Counts[Idx].get());
    TailArrays.push_back({Types[Idx], ElemCount.claimNext()});
  }
}

void IRGenSILFunction::visitAllocRefInst(swift::AllocRefInst *i) {
  // We can ignore isStackAllocationNested() here because we currently only
  // use static allocas for the stack promotion optimization. If we ever do
  // want to try dynamic allocations, we'll need to pay attention
  // (probably by just disabling the optimization).

  int StackAllocSize = -1;
  if (i->canAllocOnStack()) {
    estimateStackSize();
    // Is there enough space for stack allocation?
    StackAllocSize = IGM.IRGen.Opts.StackPromotionSizeLimit - EstimatedStackSize;
  }
  SmallVector<std::pair<SILType, llvm::Value *>, 4> TailArrays;
  buildTailArrays(*this, TailArrays, i->getTailAllocatedTypes(),
                  i->getTailAllocatedCounts());

  llvm::Value *alloced = emitClassAllocation(*this, i->getType(), i->isObjC(), i->isBare(),
                                             StackAllocSize, TailArrays);
  if (StackAllocSize >= 0) {
    // Remember that this alloc_ref allocates the object on the stack.

    StackAllocs.insert(i);
    EstimatedStackSize += StackAllocSize;
  }
  Explosion e;
  e.add(alloced);
  setLoweredExplosion(i, e);
}

void IRGenSILFunction::visitAllocRefDynamicInst(swift::AllocRefDynamicInst *i) {
  // We can ignore isStackAllocationNested() here because we currently only
  // use static allocas for the stack promotion optimization. If we ever do
  // want to try dynamic allocations, we'll need to pay attention
  // (probably by just disabling the optimization).

  int StackAllocSize = -1;
  if (i->canAllocOnStack()) {
    assert(i->isDynamicTypeDeinitAndSizeKnownEquivalentToBaseType());
    estimateStackSize();
    // Is there enough space for stack allocation?
    StackAllocSize = IGM.IRGen.Opts.StackPromotionSizeLimit - EstimatedStackSize;
  }

  SmallVector<std::pair<SILType, llvm::Value *>, 4> TailArrays;
  buildTailArrays(*this, TailArrays, i->getTailAllocatedTypes(),
                  i->getTailAllocatedCounts());

  Explosion metadata = getLoweredExplosion(i->getMetatypeOperand());
  auto metadataValue = metadata.claimNext();
  llvm::Value *alloced = emitClassAllocationDynamic(*this, metadataValue,
                                                    i->getType(), i->isObjC(),
                                                    StackAllocSize,
                                                    TailArrays);

  if (StackAllocSize >= 0) {
    // Remember that this alloc_ref_dynamic allocates the object on the stack.
    StackAllocs.insert(i);
    EstimatedStackSize += StackAllocSize;
  }

  Explosion e;
  e.add(alloced);
  setLoweredExplosion(i, e);
}

void IRGenSILFunction::visitDeallocStackInst(swift::DeallocStackInst *i) {
  if (auto *closure = dyn_cast<PartialApplyInst>(i->getOperand())) {
    assert(closure->isOnStack());
    auto stackAddr = LoweredPartialApplyAllocations[i->getOperand()];
    if (stackAddr.isValid()) {
      emitStackDeallocation(stackAddr);
    }
    return;
  }
  if (isaResultOf<BeginApplyInst>(i->getOperand())) {
    auto *mvi = getAsResultOf<BeginApplyInst>(i->getOperand());
    auto *bai = cast<BeginApplyInst>(mvi->getParent());
    // FIXME: [non_nested]
    const auto &coroutine = getLoweredCoroutine(bai->getTokenResult());
    emitDeallocYieldOnce2CoroutineFrame(*this,
                                        coroutine.getCalleeAllocatedFrame());
    return;
  }

  auto *asi = cast<AllocStackInst>(i->getOperand());

  auto allocatedType = asi->getType();
  const TypeInfo &allocatedTI = getTypeInfo(allocatedType);
  StackAddress stackAddr = getLoweredStackAddress(asi);

  allocatedTI.deallocateStack(*this, stackAddr, allocatedType);
}

void IRGenSILFunction::visitDeallocStackRefInst(DeallocStackRefInst *i) {
  Explosion self = getLoweredExplosion(i->getOperand());
  auto selfValue = self.claimNext();
  auto *ARI = i->getAllocRef();
  if (StackAllocs.count(ARI)) {
    if (IGM.IRGen.Opts.EmitStackPromotionChecks) {
      selfValue = Builder.CreateBitCast(selfValue, IGM.RefCountedPtrTy);
      emitVerifyEndOfLifetimeCall(selfValue);
    } else {
      // This has two purposes:
      // 1. Tell LLVM the lifetime of the allocated stack memory.
      // 2. Avoid tail-call optimization which may convert the call to the final
      //    release to a jump, which is done after the stack frame is
      //    destructed.
      Builder.CreateLifetimeEnd(selfValue);
    }
  }
}

void IRGenSILFunction::visitDeallocPackInst(swift::DeallocPackInst *i) {
  auto allocatedType = cast<SILPackType>(i->getOperand()->getType().getASTType());
  StackAddress stackAddr = getLoweredStackAddress(i->getOperand());
  deallocatePack(*this, stackAddr, allocatedType);
}

void IRGenSILFunction::visitDeallocPackMetadataInst(
    DeallocPackMetadataInst *i) {
  auto iter = StackPackAllocs.find(i->getIntroducer());
  if (iter == StackPackAllocs.end())
    return;
  cleanupStackAllocPacks(*this, iter->getSecond());
}

/// Returns the single allocation that \p ref can come from, or null if there
/// is none.
///
/// Looks through casts and phis. A begin_dealloc_ref is resolved through its
/// allocation operand, which the verifier requires to be an alloc_ref or
/// alloc_ref_dynamic. Its reference operand can reach the alloc_ref through a
/// struct or tuple phi, which findReferenceRoot does not look through.
static AllocRefInstBase *findDeallocatedAllocation(SILValue ref) {
  AllocRefInstBase *allocation = nullptr;
  ValueWorklist worklist(ref);
  while (SILValue value = worklist.pop()) {
    if (auto *beginDealloc = dyn_cast<BeginDeallocRefInst>(value)) {
      value = beginDealloc->getAllocation();
    } else if (auto *phi = SILArgument::asPhi(value)) {
      phi->visitIncomingPhiOperands([&](Operand *operand) {
        worklist.pushIfNotVisited(operand->get());
        return true;
      });
      continue;
    } else if (auto *svi = dyn_cast<SingleValueInstruction>(value)) {
      if (isIdentityPreservingRefCast(svi)) {
        worklist.pushIfNotVisited(svi->getOperand(0));
        continue;
      }
    }
    auto *ARI = dyn_cast<AllocRefInstBase>(value);
    if (!ARI || (allocation && allocation != ARI))
      return nullptr;
    allocation = ARI;
  }
  return allocation;
}

void IRGenSILFunction::visitDeallocRefInst(swift::DeallocRefInst *i) {
  // Lower the operand.
  Explosion self = getLoweredExplosion(i->getOperand());
  auto selfValue = self.claimNext();
  // A dealloc_ref of a stack object comes from a devirtualized release or
  // destroy, which wraps the object in a begin_dealloc_ref naming the
  // allocation. The operand may reach that begin_dealloc_ref through casts or
  // phis.
  auto *ARI = findDeallocatedAllocation(i->getOperand());
  if (ARI && StackAllocs.count(ARI)) {
    // We can ignore dealloc_refs for bare stack allocated objects.
    //
    //   %0 = alloc_ref [stack]
    //     ...
    //   dealloc_ref %0     // not needed (stems from the inlined deallocator)
    //     ...
    //   dealloc_stack_ref %0
    return;
  }
  auto classType = i->getOperand()->getType();
  SmallVector<std::pair<SILType, llvm::Value *>, 4> TailArrays;
  buildTailArrays(*this, TailArrays, i->getTailAllocatedTypes(),
                  i->getTailAllocatedCounts());
  emitClassDeallocation(*this, classType, selfValue, TailArrays);
}

void IRGenSILFunction::visitDeallocPartialRefInst(swift::DeallocPartialRefInst *i) {
  Explosion self = getLoweredExplosion(i->getInstance());
  auto selfValue = self.claimNext();
  Explosion metadata = getLoweredExplosion(i->getMetatype());
  auto metadataValue = metadata.claimNext();
  auto classType = i->getInstance()->getType();

  emitPartialClassDeallocation(*this, classType, selfValue, metadataValue);
}

void IRGenSILFunction::visitDeallocBoxInst(swift::DeallocBoxInst *i) {
  Explosion owner = getLoweredExplosion(i->getOperand());
  llvm::Value *ownerPtr = owner.claimNext();

  auto boxTy = i->getOperand()->getType().castTo<SILBoxType>();
  emitDeallocateBox(*this, ownerPtr, boxTy);
}

void IRGenSILFunction::visitAllocBoxInst(swift::AllocBoxInst *i) {
  assert(i->getBoxType()->getLayout()->getFields().size() == 1
         && "multi field boxes not implemented yet");

  // Derive name from SIL location.
  bool IsAnonymous = false;
  VarDecl *Decl = i->getDecl();
  StringRef Name = getVarName(i, IsAnonymous);
  StringRef DbgName =
# ifndef NDEBUG
    // If this is a DEBUG build, use pretty names for the LLVM IR.
    Name;
# else
    "";
# endif

  auto boxTy = i->getType().castTo<SILBoxType>();
  OwnedAddress boxWithAddr = emitAllocateBox(*this, boxTy,
                                             CurSILFn->getGenericEnvironment(),
                                             DbgName);
  setLoweredBox(i, boxWithAddr);

  if (i->getDebugScope()->getInlinedFunction()->isTransparent())
    return;

  // FIXME: This is a workaround to not produce local variables for
  // capture list arguments like "[weak self]". The better solution
  // would be to require all variables to be described with a
  // SILDebugValue(Addr) and then not describe capture list
  // arguments.
  if (Name == IGM.Context.Id_self.str())
    return;

  assert(i->getBoxType()->getLayout()->getFields().size() == 1 &&
         "box for a local variable should only have one field");
  auto SILTy = getSILBoxFieldType(
      IGM.getMaximalTypeExpansionContext(),
      i->getBoxType(), IGM.getSILModule().Types, 0);
  auto RealType = SILTy.getASTType();
  DebugTypeInfo DbgTy;
  if (Decl) {
    DbgTy = DebugTypeInfo::getLocalVariable(Decl, RealType, getTypeInfo(SILTy),
                                            IGM);
  } else if (!SILTy.hasArchetype() && !Name.empty()) {
    // Handle the cases that read from a SIL file.
    DbgTy = DebugTypeInfo::getFromTypeInfo(RealType, getTypeInfo(SILTy), IGM);
  } else {
    return;
  }

  auto VarInfo = i->getVarInfo();
  if (!VarInfo)
    return;
  auto &ti = getTypeInfo(SILTy);
  auto Storage =
      emitShadowCopyIfNeeded(boxWithAddr.getAddressPointer(), ti.getStorageType(),
                             *VarInfo, IsAnonymous,
                             i->usesMoveableValueDebugInfo(), &VarInfo->DIExpr);

  if (!IGM.DebugInfo)
    return;

  // The box content address points to the variable — one level of indirection.
  VarInfo->DIExpr.prependElements(
      {SILDIExprElement::createOperator(SILDIExprOperator::Dereference)});

  IGM.DebugInfo->emitVariableDeclaration(
      Builder, Storage, DbgTy, *VarInfo,
      InCoroContext(*CurSILFn, VarInfo->Scope), ArtificialKind::RealValue,
      AddrDbgInstrKind(i->usesMoveableValueDebugInfo()));
}

void IRGenSILFunction::visitProjectBoxInst(swift::ProjectBoxInst *i) {
  auto boxTy = i->getOperand()->getType().castTo<SILBoxType>();

  const LoweredValue &val = getLoweredValue(i->getOperand());
  if (val.isBoxWithAddress()) {
    // The operand is an alloc_box. We can directly reuse the address.
    setLoweredAddress(i, val.getAddressOfBox());
  } else {
    // The slow-path: we have to emit code to get from the box to it's
    // value address.
    Explosion box = val.getExplosion(*this, i->getOperand()->getType());
    auto addr = emitProjectBox(*this, box.claimNext(), boxTy);
    setLoweredAddress(i, addr);
  }
}

/// The schema Swift uses for a `__ptrauth` field's value outside the field.
static PointerAuthInfo
getSwiftSidePointerAuthInfo(IRGenFunction &IGF, VarDecl *field,
                            SILType fieldAddrType,
                            llvm::Value *storageAddress) {
  // Only C function pointers stay signed. Check the Clang type, since some
  // (e.g. variadic ones) are imported as OpaquePointer.
  auto clangType = cast<clang::ValueDecl>(field->getClangDecl())->getType();
  if (!clangType->isFunctionPointerType())
    return PointerAuthInfo();

  auto &schema = IGF.IGM.getOptions().PointerAuth.FunctionPointers;

  // ClangImporter imports nullable pointers as optional types.
  SILType valueType = fieldAddrType.getOptionalObjectType();
  if (!valueType)
    valueType = fieldAddrType;
  if (auto fnType = valueType.getAs<SILFunctionType>())
    return PointerAuthInfo::emit(IGF, schema, storageAddress,
                                 PointerAuthEntity(fnType));

  // No Swift function type, so the value is signed as in C.
  if (!schema)
    return PointerAuthInfo();
  uint64_t discriminator = 0;
  switch (schema.getOtherDiscrimination()) {
  case PointerAuthSchema::Discrimination::None:
    break;
  case PointerAuthSchema::Discrimination::Type:
    discriminator = const_cast<clang::ASTContext &>(IGF.IGM.getClangASTContext())
                        .getPointerAuthTypeDiscriminator(
                            clangType->getPointeeType());
    break;
  case PointerAuthSchema::Discrimination::Decl:
    llvm_unreachable("function pointers are not decl-discriminated");
  case PointerAuthSchema::Discrimination::Constant:
    discriminator = schema.getConstantDiscrimination();
    break;
  }
  return PointerAuthInfo::emit(
      IGF, schema, storageAddress,
      llvm::ConstantInt::get(IGF.IGM.Int64Ty, discriminator));
}

static ExclusivityFlags getExclusivityAction(SILAccessKind kind) {
  switch (kind) {
  case SILAccessKind::Read:
    return ExclusivityFlags::Read;
  case SILAccessKind::Modify:
    return ExclusivityFlags::Modify;
  case SILAccessKind::Init:
  case SILAccessKind::Deinit:
    llvm_unreachable("init/deinit access should not use dynamic enforcement");
  }
  llvm_unreachable("bad access kind");
}

static ExclusivityFlags getExclusivityFlags(SILModule &M,
                                            SILAccessKind kind,
                                            bool noNestedConflict) {
  auto flags = getExclusivityAction(kind);

  if (!noNestedConflict)
    flags |= ExclusivityFlags::Tracking;

  return flags;
}

static SILAccessEnforcement getEffectiveEnforcement(IRGenFunction &IGF,
                                                    BeginAccessInst *access) {
  auto enforcement = access->getEnforcement();

  // Don't use dynamic enforcement for known-empty types; there's no
  // actual memory there, and the address may not be valid and unique.
  // This is really a hack; we don't necessarily know that all clients
  // will agree whether a type is empty.  On the other hand, the situations
  // where IRGen generates a meaningless address should always be a subset
  // of cases where this triggers, because of the restrictions on abstracting
  // over addresses and the fact that we use static enforcement on inouts.
  if (enforcement == SILAccessEnforcement::Dynamic &&
      IGF.IGM.getTypeInfo(access->getSource()->getType())
             .isKnownEmpty(ResilienceExpansion::Maximal)) {
    return SILAccessEnforcement::Unsafe;
  }

  // Don't use dynamic enforcement if it has been disabled on the command line.
  if (enforcement == SILAccessEnforcement::Dynamic &&
      !IGF.getSILModule().getOptions().EnforceExclusivityDynamic)
    return SILAccessEnforcement::Unsafe;

  return enforcement;
}

template <class BeginAccessInst>
static ExclusivityFlags getExclusivityFlags(BeginAccessInst *i) {
  return getExclusivityFlags(i->getModule(), i->getAccessKind(),
                             i->hasNoNestedConflict());
}

void IRGenSILFunction::visitBeginAccessInst(BeginAccessInst *access) {
  Address addr = getLoweredAddress(access->getOperand());
  switch (getEffectiveEnforcement(*this, access)) {
  case SILAccessEnforcement::Unknown:
    llvm_unreachable("unknown access enforcement in IRGen!");

  case SILAccessEnforcement::Static:
  case SILAccessEnforcement::Unsafe:
    // nothing to do
    setLoweredAddress(access, addr);
    return;

  case SILAccessEnforcement::Dynamic: {
    llvm::Value *scratch = createAlloca(IGM.getFixedBufferTy(),
                                        IGM.getPointerAlignment(),
                                        "access-scratch").getAddress();
    Builder.CreateLifetimeStart(scratch);

    llvm::Value *pointer =
      Builder.CreateBitCast(addr.getAddress(), IGM.Int8PtrTy);
    llvm::Value *flags =
      llvm::ConstantInt::get(IGM.SizeTy, uint64_t(getExclusivityFlags(access)));
    llvm::Value *pc = llvm::ConstantPointerNull::get(IGM.Int8PtrTy);
    auto call = Builder.CreateCall(IGM.getBeginAccessFunctionPointer(),
                                   {pointer, scratch, flags, pc});
    call->setDoesNotThrow();

    setLoweredDynamicallyEnforcedAddress(access, addr, scratch);
    return;
  }
  case SILAccessEnforcement::Signed: {
    auto &ti = getTypeInfo(access->getType());
    auto *sea = cast<StructElementAddrInst>(access->getOperand());
    if (access->getAccessKind() == SILAccessKind::Read) {
      // When we see a signed read access, generate code to:
      // authenticate the signed pointer if non-null, and store the
      // authenticated value to a shadow stack location. Set the lowered address
      // of the access to this stack location.
      auto pointerAuthQual = sea->getField()->getPointerAuthQualifier();
      auto *pointerToSignedFptr = getLoweredAddress(sea).getAddress();
      auto *signedFptr = Builder.CreateLoad(pointerToSignedFptr, IGM.PtrTy,
                                            IGM.getPointerAlignment());

      // Create a stack temporary.
      auto temp = ti.allocateStack(*this, access->getType(), "ptrauth.temp");
      auto *tempAddressToIntPtr =
          Builder.CreateBitCast(temp.getAddressPointer(), IGM.PtrTy);

      // Branch based on pointer is null or not.
      llvm::Value *cond = Builder.CreateICmpNE(
          signedFptr, llvm::ConstantPointerNull::get(IGM.PtrTy));
      auto *resignNonNull = createBasicBlock("resign-nonnull");
      auto *resignNull = createBasicBlock("resign-null");
      auto *resignCont = createBasicBlock("resign-cont");
      Builder.CreateCondBr(cond, resignNonNull, resignNull);

      // Resign if non-null.
      Builder.emitBlock(resignNonNull);
      auto oldAuthInfo =
          PointerAuthInfo::emit(*this, pointerAuthQual, pointerToSignedFptr);
      auto newAuthInfo = getSwiftSidePointerAuthInfo(
          *this, sea->getField(), sea->getType(), pointerToSignedFptr);
      auto *resignedFptr =
          emitPointerAuthResign(*this, signedFptr, oldAuthInfo, newAuthInfo);
      Builder.CreateStore(resignedFptr, tempAddressToIntPtr,
                          IGM.getPointerAlignment());
      Builder.CreateBr(resignCont);

      // If null, no need to resign.
      Builder.emitBlock(resignNull);
      Builder.CreateStore(signedFptr, tempAddressToIntPtr,
                          IGM.getPointerAlignment());
      Builder.CreateBr(resignCont);

      Builder.emitBlock(resignCont);
      setLoweredAddress(access, temp.getAddress());
      return;
    }
    if (access->getAccessKind() == SILAccessKind::Modify ||
        access->getAccessKind() == SILAccessKind::Init) {
      // When we see a signed modify access, create a shadow stack location and
      // set the lowered address of the access to this stack location.
      auto temp = ti.allocateStack(*this, access->getType(), "ptrauth.temp");
      setLoweredAddress(access, temp.getAddress());
      return;
    }
    llvm_unreachable("Incompatible access kind with begin_access [signed]");
  }
  }
  llvm_unreachable("bad access enforcement");
}

static bool hasBeenInlined(BeginUnpairedAccessInst *access) {
  // Check to see if the buffer is defined locally.
  return isa<AllocStackInst>(access->getBuffer());
}

void IRGenSILFunction::visitBeginUnpairedAccessInst(
                                              BeginUnpairedAccessInst *access) {
  Address addr = getLoweredAddress(access->getSource());
  switch (access->getEnforcement()) {
  case SILAccessEnforcement::Unknown:
    llvm_unreachable("unknown access enforcement in IRGen!");

  case SILAccessEnforcement::Static:
  case SILAccessEnforcement::Unsafe:
  case SILAccessEnforcement::Signed:
    // nothing to do
    return;

  case SILAccessEnforcement::Dynamic: {
    // In Embedded Swift, suppress the swift_beginAccess call if dynamic
    // exclusivity is not enabled.
    if (getSILModule().getOptions().EmbeddedSwift &&
        !getSILModule().getOptions().EnforceExclusivityDynamic)
      return;

    llvm::Value *scratch = getLoweredAddress(access->getBuffer()).getAddress();

    llvm::Value *pointer =
      Builder.CreateBitCast(addr.getAddress(), IGM.Int8PtrTy);
    llvm::Value *flags =
      llvm::ConstantInt::get(IGM.SizeTy, uint64_t(getExclusivityFlags(access)));

    // Compute the effective PC of the access.
    // Since begin_unpaired_access is designed for materializeForSet, our
    // heuristic here is as well: we've either been inlined, in which case
    // we should use the current PC (i.e. pass null), or we haven't,
    // in which case we should use the caller, which is generally ok because
    // materializeForSet can't usually be thunked.
    llvm::Value *pc;
    // Wasm doesn't have returnaddress because it can't access call frame
    // for security purposes
    if (IGM.Triple.isWasm() || hasBeenInlined(access)) {
      pc = llvm::ConstantPointerNull::get(IGM.Int8PtrTy);
    } else {
      pc = Builder.CreateIntrinsicCall(
          llvm::Intrinsic::returnaddress,
          // returnaddress is overloaded on the returned pointer type;
          // `swift_beginAccess` parameter `pc` is a `ptr` in the default
          // address space.
          /*typeArgs=*/{IGM.PtrTy}, {llvm::ConstantInt::get(IGM.Int32Ty, 0)});
    }

    auto call = Builder.CreateCall(IGM.getBeginAccessFunctionPointer(),
                                   {pointer, scratch, flags, pc});
    call->setDoesNotThrow();
    return;
  }
  }
  llvm_unreachable("bad access enforcement");
}

void IRGenSILFunction::visitEndAccessInst(EndAccessInst *i) {
  auto access = i->getBeginAccess();
  switch (getEffectiveEnforcement(*this, access)) {
  case SILAccessEnforcement::Unknown:
    llvm_unreachable("unknown access enforcement in IRGen!");

  case SILAccessEnforcement::Static:
  case SILAccessEnforcement::Unsafe:
    // nothing to do
    return;

  case SILAccessEnforcement::Dynamic: {
    if (access->hasNoNestedConflict())
      return;

    auto scratch = getLoweredDynamicEnforcementScratchBuffer(access);

    auto call =
        Builder.CreateCall(IGM.getEndAccessFunctionPointer(), {scratch});
    call->setDoesNotThrow();

    Builder.CreateLifetimeEnd(scratch);
    return;
  }

  case SILAccessEnforcement::Signed: {
    if (access->getAccessKind() != SILAccessKind::Modify &&
        access->getAccessKind() != SILAccessKind::Init) {
      // nothing to do.
      return;
    }
    // When we see a signed modify access, get the lowered address of the
    // access which is the shadow stack slot, sign the value if non-null and
    // write back to the struct field.
    auto *sea = cast<StructElementAddrInst>(access->getOperand());
    auto pointerAuthQual = cast<StructElementAddrInst>(access->getOperand())
                               ->getField()
                               ->getPointerAuthQualifier();
    auto *pointerToSignedFptr =
        getLoweredAddress(access->getOperand()).getAddress();
    auto tempAddress = getLoweredAddress(access).getAddress();
    auto *tempAddressValue = Builder.CreateLoad(tempAddress, IGM.PtrTy,
                                                IGM.getPointerAlignment());
    // Branch based on value is null or not.
    llvm::Value *cond = Builder.CreateICmpNE(
        tempAddressValue, llvm::ConstantPointerNull::get(IGM.PtrTy));
    auto *resignNonNull = createBasicBlock("resign-nonnull");
    auto *resignNull = createBasicBlock("resign-null");
    auto *resignCont = createBasicBlock("resign-cont");

    Builder.CreateCondBr(cond, resignNonNull, resignNull);

    Builder.emitBlock(resignNonNull);

    // If non-null, sign or resign.
    auto oldAuthInfo =
        getSwiftSidePointerAuthInfo(*this, sea->getField(),
                                    sea->getType(), tempAddress);
    auto newAuthInfo =
        PointerAuthInfo::emit(*this, pointerAuthQual, pointerToSignedFptr);
    auto *signedFptr = emitPointerAuthResign(*this, tempAddressValue,
                                             oldAuthInfo, newAuthInfo);
    Builder.CreateStore(signedFptr, pointerToSignedFptr, IGM.getPointerAlignment());

    Builder.CreateBr(resignCont);

    // If null, no need to resign
    Builder.emitBlock(resignNull);
    Builder.CreateStore(tempAddressValue, pointerToSignedFptr, IGM.getPointerAlignment());
    Builder.CreateBr(resignCont);

    Builder.emitBlock(resignCont);
    return;
  }
  }
  llvm_unreachable("bad access enforcement");
}

void IRGenSILFunction::visitEndUnpairedAccessInst(EndUnpairedAccessInst *i) {
  switch (i->getEnforcement()) {
  case SILAccessEnforcement::Unknown:
    llvm_unreachable("unknown access enforcement in IRGen!");

  case SILAccessEnforcement::Static:
  case SILAccessEnforcement::Unsafe:
  case SILAccessEnforcement::Signed:
    // nothing to do
    return;

  case SILAccessEnforcement::Dynamic: {
    // In Embedded Swift, suppress the swift_endAccess call if dynamic
    // exclusivity is not enabled.
    if (getSILModule().getOptions().EmbeddedSwift &&
        !getSILModule().getOptions().EnforceExclusivityDynamic)
      return;

    auto scratch = getLoweredAddress(i->getBuffer()).getAddress();

    auto call =
        Builder.CreateCall(IGM.getEndAccessFunctionPointer(), {scratch});
    call->setDoesNotThrow();
    return;
  }
  }
  llvm_unreachable("bad access enforcement");
}

void IRGenSILFunction::visitConvertFunctionInst(swift::ConvertFunctionInst *i) {
  auto &lv = getLoweredValue(i->getOperand());
  if (lv.kind == LoweredValue::Kind::ObjCMethod) {
    // LoadableByAddress lowering will insert convert_function instructions to
    // change the type of a partial_apply instruction involving a objc_method
    // convention, to change the partial_apply's SIL type (rewriting large types
    // to @in_guaranteed/@out). This is important for pointer authentication.

    // The convert_function instruction will carry the desired SIL type.
    // Here we just forward the objective-c method.
    auto &objcMethod = lv.getObjCMethod();
    setLoweredObjCMethod(i, objcMethod.getMethod());
    return;
  }

  // This instruction is specified to be a no-op.
  Explosion temp = getLoweredExplosion(i->getOperand());

  auto fnType = i->getType().castTo<SILFunctionType>();
  if (temp.size() == 1 &&
      fnType->getRepresentation() != SILFunctionType::Representation::Block) {
    auto *fn = temp.claimNext();
    Explosion res;
    auto &fnTI = IGM.getTypeInfoForLowered(fnType);
    auto &fnNative = fnTI.nativeReturnValueSchema(IGM);
    llvm::Value *newFn =
        Builder.CreateBitCast(fn, fnNative.getExpandedType(IGM));
    extractScalarResults(*this, newFn->getType(), newFn, res);

    setLoweredExplosion(i, res);
    return;
  }

  setLoweredExplosion(i, temp);
}

void IRGenSILFunction::visitConvertEscapeToNoEscapeInst(
    swift::ConvertEscapeToNoEscapeInst *i) {
  // This instruction makes the context trivial, unless the result is an
  // at-most-once closure, whose context remains a real refcounted
  // object that must still be retained/released/destroyed correctly.
  bool contextIsTrivial =
      i->getType().castTo<SILFunctionType>()->isTrivialNoEscape();
  Explosion in = getLoweredExplosion(i->getOperand());
  Explosion out;
  // Differentiable functions contain multiple pairs of fn and ctx pointer.
  for (unsigned index : range(in.size() / 2)) {
    (void)index;
    llvm::Value *fn = in.claimNext();
    llvm::Value *ctx = in.claimNext();
    out.add(fn);
    out.add(contextIsTrivial ? Builder.CreateBitCast(ctx, IGM.OpaquePtrTy)
                             : ctx);
  }
  setLoweredExplosion(i, out);
}

void IRGenSILFunction::visitAddressToPointerInst(swift::AddressToPointerInst *i)
{
  Explosion to;
  llvm::Value *addrValue = getLoweredAddress(i->getOperand()).getAddress();
  if (addrValue->getType() != IGM.Int8PtrTy)
    addrValue = Builder.CreateBitCast(addrValue, IGM.Int8PtrTy);
  to.add(addrValue);
  setLoweredExplosion(i, to);
}

// Ignores the isStrict flag because Swift TBAA is not lowered into LLVM IR.
void IRGenSILFunction::visitPointerToAddressInst(swift::PointerToAddressInst *i)
{
  Explosion from = getLoweredExplosion(i->getOperand());
  llvm::Value *ptrValue = from.claimNext();

  auto &ti = getTypeInfo(i->getType());

  ptrValue = Builder.CreateBitCast(ptrValue, IGM.PtrTy);

  if (i->alignment())
    setLoweredAddress(i, Address(ptrValue, ti.getStorageType(),
                                 Alignment(i->alignment()->value())));
  else
    setLoweredAddress(i, ti.getAddressForPointer(ptrValue));
}

static void emitPointerCastInst(IRGenSILFunction &IGF,
                                SILValue src,
                                SILValue dest,
                                const TypeInfo &ti) {
  Explosion from = IGF.getLoweredExplosion(src);
  llvm::Value *ptrValue = from.claimNext();
  // The input may have witness tables or other additional data, but the class
  // reference is always first.
  (void)from.claimAll();

  auto schema = ti.getSchema();
  assert(schema.size() == 1
         && schema[0].isScalar()
         && "pointer schema is not a single scalar?!");
  auto castToType = schema[0].getScalarType();

  // A retainable pointer representation may be wrapped in an optional, so we
  // need to provide inttoptr/ptrtoint in addition to bitcast.
  ptrValue = IGF.Builder.CreateBitOrPointerCast(ptrValue, castToType);

  Explosion to;
  to.add(ptrValue);
  IGF.setLoweredExplosion(dest, to);
}

void IRGenSILFunction::visitUncheckedRefCastInst(
                                             swift::UncheckedRefCastInst *i) {
  auto &ti = getTypeInfo(i->getType());
  emitPointerCastInst(*this, i->getOperand(), i, ti);
}

// TODO: Although runtime checks are not required, we get them anyway when
// asking the runtime to perform this cast. If this is a performance impact, we
// can add a CheckedCastMode::Unchecked.
void IRGenSILFunction::
visitUncheckedRefCastAddrInst(swift::UncheckedRefCastAddrInst *i) {
  Address dest = getLoweredAddress(i->getDest());
  Address src = getLoweredAddress(i->getSrc());
  emitCheckedCast(*this,
                  src, i->getSourceFormalType(),
                  dest, i->getTargetFormalType(),
                  CastConsumptionKind::TakeAlways,
                  CheckedCastMode::Unconditional,
                  CheckedCastInstOptions());
}

void IRGenSILFunction::visitUncheckedAddrCastInst(
                                             swift::UncheckedAddrCastInst *i) {
  auto addr = getLoweredAddress(i->getOperand());
  auto &ti = getTypeInfo(i->getType());
  auto result = Builder.CreateElementBitCast(addr, ti.getStorageType());
  setLoweredAddress(i, result);
}

static bool isStructurallySame(const llvm::Type *T1, const llvm::Type *T2) {
  if (T1 == T2) return true;

  if (auto *S1 = dyn_cast<llvm::StructType>(T1))
    if (auto *S2 = dyn_cast<llvm::StructType>(T2))
      return S1->isLayoutIdentical(const_cast<llvm::StructType*>(S2));
  return false;
}

// Emit a trap in the event a type does not match expected layout constraints.
//
// We can hit this case in specialized functions even for correct user code.
// If the user dynamically checks for correct type sizes in the generic
// function, a specialized function can contain the (not executed) bitcast
// with mismatching fixed sizes.
// Usually llvm can eliminate this code again because the user's safety
// check should be constant foldable on llvm level.
static void emitTrapAndUndefValue(IRGenSILFunction &IGF,
                                  Explosion &in,
                                  Explosion &out,
                                  const LoadableTypeInfo &outTI) {
  llvm::BasicBlock *failBB =
    llvm::BasicBlock::Create(IGF.IGM.getLLVMContext());
  IGF.Builder.CreateBr(failBB);
  IGF.FailBBs.push_back(failBB);

  IGF.Builder.emitBlock(failBB);
  IGF.emitTrap("mismatching type layouts", /*EmitUnreachable=*/true);

  llvm::BasicBlock *contBB = llvm::BasicBlock::Create(IGF.IGM.getLLVMContext());
  IGF.Builder.emitBlock(contBB);
  (void)in.claimAll();
  for (auto schema : outTI.getSchema())
    out.add(llvm::UndefValue::get(schema.getScalarType()));
}

/// Whether two loadable types explode to the same sequence of scalar/aggregate
/// element types. Types can share a storage type but still differ here (e.g. a
/// pointer exploded as `ptr` vs. as an integer word), which matters when
/// deciding whether an explosion can be transferred verbatim.
static bool haveSameExplosionSchema(IRGenModule &IGM,
                                    const LoadableTypeInfo &lhs,
                                    const LoadableTypeInfo &rhs) {
  ExplosionSchema lhsSchema, rhsSchema;
  lhs.getSchema(lhsSchema);
  rhs.getSchema(rhsSchema);
  if (lhsSchema.size() != rhsSchema.size())
    return false;
  for (unsigned i = 0, n = lhsSchema.size(); i != n; ++i) {
    const auto &l = lhsSchema[i];
    const auto &r = rhsSchema[i];
    if (l.isScalar() != r.isScalar())
      return false;
    if (l.isScalar() && l.getScalarType() != r.getScalarType())
      return false;
  }
  return true;
}

static void emitUncheckedValueBitCast(IRGenSILFunction &IGF,
                                      SourceLoc loc,
                                      Explosion &in,
                                      const LoadableTypeInfo &inTI,
                                      Explosion &out,
                                      const LoadableTypeInfo &outTI) {
  // If the transfer is doable bitwise, and if the elements of the explosion are
  // the same type, then just transfer the elements.
  //
  // Comparing the storage types is not enough: two types can share the same
  // (opaque) storage type yet explode to different scalar types -- e.g. a
  // single-pointer C union stored as an integer word vs. an
  // `Optional<UnsafePointer>` exploded as `ptr`. Transferring the explosion
  // directly in that case would hand a value of the wrong type to the
  // destination, so also require the explosion schemas to match element-wise;
  // otherwise fall through to the stack path, which reloads with the
  // destination's schema.
  if (inTI.isBitwiseTakable(ResilienceExpansion::Maximal) &&
      outTI.isBitwiseTakable(ResilienceExpansion::Maximal) &&
      isStructurallySame(inTI.getStorageType(), outTI.getStorageType()) &&
      haveSameExplosionSchema(IGF.IGM, inTI, outTI)) {
    in.transferInto(out, in.size());
    return;
  }

  // A zero-sized result has no bits to reload. Some such types (e.g. enums
  // with no or one case) have an unsized storage type, which can't be
  // allocated.
  if (outTI.getFixedSize().isZero()) {
    (void)in.claimAll();
    return;
  }

  // TODO: We could do bitcasts entirely in the value domain in some cases, but
  // for simplicity, let's just always go through the stack for now.

  // Create the allocation.
  auto inStorage = IGF.createAlloca(inTI.getStorageType(),
                                  std::max(inTI.getFixedAlignment(),
                                           outTI.getFixedAlignment()),
                                  "bitcast");

  auto maxSize = std::max(inTI.getFixedSize(), outTI.getFixedSize());
  IGF.Builder.CreateLifetimeStart(inStorage, maxSize);

  // Store the 'in' value.
  inTI.initialize(IGF, in, inStorage, false);
  // Load the 'out' value as the destination type.
  auto outStorage =
      IGF.Builder.CreateElementBitCast(inStorage, outTI.getStorageType());
  outTI.loadAsTake(IGF, outStorage, out);

  IGF.Builder.CreateLifetimeEnd(inStorage, maxSize);
  return;
}

static void emitValueBitwiseCast(IRGenSILFunction &IGF,
                                 SourceLoc loc,
                                 Explosion &in,
                                 const LoadableTypeInfo &inTI,
                                 Explosion &out,
                                 const LoadableTypeInfo &outTI) {
  // Unfortunately, we can't check this invariant until we get to IRGen, since
  // the AST and SIL don't know anything about type layout.
  if (inTI.getFixedSize() < outTI.getFixedSize()) {
    emitTrapAndUndefValue(IGF, in, out, outTI);
    return;
  }
  emitUncheckedValueBitCast(IGF, loc, in, inTI, out, outTI);
}

void IRGenSILFunction::visitUncheckedTrivialBitCastInst(
                                      swift::UncheckedTrivialBitCastInst *i) {
  Explosion in = getLoweredExplosion(i->getOperand());
  Explosion out;

  emitValueBitwiseCast(*this, i->getLoc().getSourceLoc(),
            in,  cast<LoadableTypeInfo>(getTypeInfo(i->getOperand()->getType())),
            out, cast<LoadableTypeInfo>(getTypeInfo(i->getType())));

  setLoweredExplosion(i, out);
}

void IRGenSILFunction::
visitUncheckedBitwiseCastInst(swift::UncheckedBitwiseCastInst *i) {
  Explosion in = getLoweredExplosion(i->getOperand());
  Explosion out;

  emitValueBitwiseCast(*this, i->getLoc().getSourceLoc(),
            in,  cast<LoadableTypeInfo>(getTypeInfo(i->getOperand()->getType())),
            out, cast<LoadableTypeInfo>(getTypeInfo(i->getType())));

  setLoweredExplosion(i, out);
}

void IRGenSILFunction::visitRefToRawPointerInst(
                                             swift::RefToRawPointerInst *i) {
  auto &ti = getTypeInfo(i->getType());
  emitPointerCastInst(*this, i->getOperand(), i, ti);
}

void IRGenSILFunction::visitRawPointerToRefInst(swift::RawPointerToRefInst *i) {
  auto &ti = getTypeInfo(i->getType());
  emitPointerCastInst(*this, i->getOperand(), i, ti);
}

// SIL scalar conversions which never change the IR type.
// FIXME: Except for optionals, which get bit-packed into an integer.
static void trivialRefConversion(IRGenSILFunction &IGF,
                                 SILValue input,
                                 SILValue result) {
  Explosion temp = IGF.getLoweredExplosion(input);
  auto &inputTI = IGF.getTypeInfo(input->getType());
  auto &resultTI = IGF.getTypeInfo(result->getType());

  // If the types are the same, forward the existing value.
  if (inputTI.getStorageType() == resultTI.getStorageType()) {
    IGF.setLoweredExplosion(result, temp);
    return;
  }

  auto schema = resultTI.getSchema();
  Explosion out;

  for (auto schemaElt : schema) {
    auto resultTy = schemaElt.getScalarType();

    llvm::Value *value = temp.claimNext();
    if (value->getType() == resultTy) {
      // Nothing to do.  This happens with the unowned conversions.
    } else if (resultTy->isPointerTy()) {
      value = IGF.Builder.CreateIntToPtr(value, resultTy);
    } else {
      value = IGF.Builder.CreatePtrToInt(value, resultTy);
    }
    out.add(value);
  }

  IGF.setLoweredExplosion(result, out);
}

// SIL scalar conversions which never change the IR type.
// FIXME: Except for optionals, which get bit-packed into an integer.
#define NOOP_CONVERSION(KIND)                                     \
void IRGenSILFunction::visit##KIND##Inst(swift::KIND##Inst *i) {  \
  ::trivialRefConversion(*this, i->getOperand(), i); \
}
#define LOADABLE_REF_STORAGE(Name, ...) \
  NOOP_CONVERSION(Name##ToRef) \
  NOOP_CONVERSION(RefTo##Name)
#include "swift/AST/ReferenceStorage.def"
#undef NOOP_CONVERSION

void IRGenSILFunction::visitThinToThickFunctionInst(
                                            swift::ThinToThickFunctionInst *i) {
  // Take the incoming function pointer and add a null context pointer to it.
  Explosion from = getLoweredExplosion(i->getOperand());
  Explosion to;
  to.add(Builder.CreateBitCast(from.claimNext(), IGM.FunctionPtrTy));
  auto fnTy = i->getType().castTo<SILFunctionType>();
  if (fnTy->isNondeinitable())
    to.add(IGM.getAddrOfExactlyOnceSharedContext());
  else if (fnTy->isTrivialNoEscape())
    to.add(llvm::ConstantPointerNull::get(IGM.OpaquePtrTy));
  else
    to.add(IGM.RefCountedNull);
  setLoweredExplosion(i, to);
}

void IRGenSILFunction::visitThickToObjCMetatypeInst(ThickToObjCMetatypeInst *i){
  Explosion from = getLoweredExplosion(i->getOperand());
  llvm::Value *swiftMeta = from.claimNext();
  // Claim any conformances.
  (void)from.claimAll();
  CanType instanceType(i->getType().castTo<AnyMetatypeType>().getInstanceType());
  Explosion to;
  auto deploymentAvailability =
      AvailabilityRange::forDeploymentTarget(IGM.Context);
  auto getObjCMetatypeFromMetadataAvail =
      IGM.Context.getGetObjCMetatypeFromMetadataAvailability();
  // Use getObjCMetatypeFromMetadata if available. Otherwise, use old
  // getObjCClassFromMetadata.
  if (deploymentAvailability.isContainedIn(getObjCMetatypeFromMetadataAvail)) {
    llvm::Value *objcMetatypePtr =
        emitObjCMetatypeForMetatype(*this, swiftMeta, instanceType);
    to.add(Builder.CreateBitCast(objcMetatypePtr, IGM.ObjCPtrTy));
  } else {
    llvm::Value *classPtr =
        emitClassHeapMetadataRefForMetatype(*this, swiftMeta, instanceType);
    to.add(Builder.CreateBitCast(classPtr, IGM.ObjCClassPtrTy));
  }
  setLoweredExplosion(i, to);
}

void IRGenSILFunction::visitObjCToThickMetatypeInst(
                         ObjCToThickMetatypeInst *i) {
  Explosion from = getLoweredExplosion(i->getOperand());
  llvm::Value *classPtr = from.claimNext();

  // Fetch the metadata for that class.
  Explosion to;
  auto metadata = emitObjCMetadataRefForMetadata(*this, classPtr);
  to.add(metadata);
  setLoweredExplosion(i, to);
}

void IRGenSILFunction::visitUnconditionalCheckedCastInst(
                                       swift::UnconditionalCheckedCastInst *i) {
  Explosion value = getLoweredExplosion(i->getOperand());
  Explosion ex;
  emitScalarCheckedCast(*this, value,
                        i->getSourceLoweredType(),
                        i->getSourceFormalType(),
                        i->getTargetLoweredType(),
                        i->getTargetFormalType(),
                        CheckedCastMode::Unconditional,
                        i->getCheckedCastOptions(),
                        ex);
  setLoweredExplosion(i, ex);
}

void IRGenSILFunction::visitObjCMetatypeToObjectInst(
                                                  ObjCMetatypeToObjectInst *i){
  // Bitcast the @objc metatype reference, which is already an ObjC object, to
  // the destination type.
  Explosion from = getLoweredExplosion(i->getOperand());
  llvm::Value *value = from.claimNext();
  value = Builder.CreateBitCast(value, IGM.UnknownRefCountedPtrTy);
  Explosion to;
  to.add(value);
  setLoweredExplosion(i, to);
}

void IRGenSILFunction::visitObjCExistentialMetatypeToObjectInst(
                                       ObjCExistentialMetatypeToObjectInst *i){
  // Bitcast the @objc metatype reference, which is already an ObjC object, to
  // the destination type. The metatype may carry additional witness tables we
  // can drop.
  Explosion from = getLoweredExplosion(i->getOperand());
  llvm::Value *value = from.claimNext();
  (void)from.claimAll();
  value = Builder.CreateBitCast(value, IGM.UnknownRefCountedPtrTy);
  Explosion to;
  to.add(value);
  setLoweredExplosion(i, to);
}

void IRGenSILFunction::visitObjCProtocolInst(ObjCProtocolInst *i) {
  // Get the protocol reference.
  llvm::Value *protoRef = emitReferenceToObjCProtocol(*this, i->getProtocol());
  // Bitcast it to the class reference type.
  protoRef = Builder.CreateBitCast(protoRef,
                                   getTypeInfo(i->getType()).getStorageType());
  Explosion ex;
  ex.add(protoRef);
  setLoweredExplosion(i, ex);
}

void IRGenSILFunction::visitRefToBridgeObjectInst(
                                              swift::RefToBridgeObjectInst *i) {
  Explosion refEx = getLoweredExplosion(i->getOperand(0));
  llvm::Value *ref = refEx.claimNext();

  Explosion bitsEx = getLoweredExplosion(i->getBitsOperand());
  llvm::Value *bits = bitsEx.claimNext();

  // Mask the bits into the pointer representation.
  llvm::Value *val = Builder.CreatePtrToInt(ref, IGM.SizeTy);
  val = Builder.CreateOr(val, bits);
  val = Builder.CreateIntToPtr(val, IGM.BridgeObjectPtrTy);

  Explosion resultEx;
  resultEx.add(val);

  setLoweredExplosion(i, resultEx);
}

void IRGenSILFunction::
visitClassifyBridgeObjectInst(ClassifyBridgeObjectInst *i) {
  Explosion boEx = getLoweredExplosion(i->getOperand());
  llvm::Value *bridgeVal = boEx.claimNext();
  bridgeVal = Builder.CreatePtrToInt(bridgeVal, IGM.SizeTy);

  // This returns two bits, the first of which is "is Objective-C object", the
  // second is "is Objective-C Tagged Pointer".  Each of these bits is computed
  // by checking to see if some other bits are non-zero in the BridgeObject.
  auto bitsNonZero = [&](const SpareBitVector &bits) -> llvm::Value* {
    // If this target doesn't have the specified field, just produce false.
    if (!bits.any())
      return Builder.getInt1(0);

    llvm::Value *bitsValue =
      Builder.CreateAnd(bridgeVal, Builder.getInt(bits.asAPInt()));
    return
      Builder.CreateICmpNE(bitsValue, llvm::ConstantInt::get(IGM.SizeTy, 0));
  };

  Explosion wordEx;
  wordEx.add(bitsNonZero(IGM.TargetInfo.IsObjCPointerBit));
  wordEx.add(bitsNonZero(IGM.TargetInfo.ObjCPointerReservedBits));
  setLoweredExplosion(i, wordEx);
}

void IRGenSILFunction::visitValueToBridgeObjectInst(
    ValueToBridgeObjectInst *i) {
  Explosion in = getLoweredExplosion(i->getOperand());
  Explosion out;

  emitValueBitwiseCast(
      *this, i->getLoc().getSourceLoc(), in,
      cast<LoadableTypeInfo>(getTypeInfo(i->getOperand()->getType())), out,
      cast<LoadableTypeInfo>(getTypeInfo(i->getType())));

  setLoweredExplosion(i, out);
}

void IRGenSILFunction::visitBridgeObjectToRefInst(
                                              swift::BridgeObjectToRefInst *i) {
  Explosion boEx = getLoweredExplosion(i->getOperand());
  llvm::Value *bo = boEx.claimNext();
  Explosion resultEx;

  auto &refTI = getTypeInfo(i->getType());
  llvm::Type *refType = refTI.getSchema()[0].getScalarType();

  // If the value is an ObjC tagged pointer, pass it through verbatim.
  llvm::BasicBlock *taggedCont = nullptr,
    *tagged = nullptr,
    *notTagged = nullptr;
  llvm::Value *taggedRef = nullptr;
  llvm::Value *boBits = nullptr;

  ClassDecl *Cl = i->getType().getClassDecl();
  if (IGM.TargetInfo.hasObjCTaggedPointers() &&
      (!Cl || !isKnownNotTaggedPointer(IGM, Cl))) {
    boBits = Builder.CreatePtrToInt(bo, IGM.SizeTy);
    APInt maskValue = IGM.TargetInfo.ObjCPointerReservedBits.asAPInt();
    llvm::Value *mask = Builder.getInt(maskValue);
    llvm::Value *reserved = Builder.CreateAnd(boBits, mask);
    llvm::Value *cond = Builder.CreateICmpEQ(reserved,
                                         llvm::ConstantInt::get(IGM.SizeTy, 0));
    tagged = createBasicBlock("tagged-pointer"),
    notTagged = createBasicBlock("not-tagged-pointer");
    taggedCont = createBasicBlock("tagged-cont");

    Builder.CreateCondBr(cond, notTagged, tagged);

    Builder.emitBlock(tagged);
    taggedRef = Builder.CreateBitCast(bo, refType);
    Builder.CreateBr(taggedCont);

    // If it's not a tagged pointer, mask off the spare bits.
    Builder.emitBlock(notTagged);
  }

  // Mask off the spare bits (if they exist).
  auto &spareBits = IGM.getHeapObjectSpareBits();
  llvm::Value *result;
  if (spareBits.any()) {
    APInt maskValue = ~spareBits.asAPInt();

    if (!boBits)
      boBits = Builder.CreatePtrToInt(bo, IGM.SizeTy);

    llvm::Value *mask = llvm::ConstantInt::get(IGM.getLLVMContext(), maskValue);
    llvm::Value *masked = Builder.CreateAnd(boBits, mask);
    result = Builder.CreateIntToPtr(masked, refType);
  } else {
    result = Builder.CreateBitCast(bo, refType);
  }

  if (taggedCont) {
    Builder.CreateBr(taggedCont);

    Builder.emitBlock(taggedCont);

    auto phi = Builder.CreatePHI(refType, 2);
    phi->addIncoming(taggedRef, tagged);
    phi->addIncoming(result, notTagged);

    result = phi;
  }

  resultEx.add(result);
  setLoweredExplosion(i, resultEx);
}

void IRGenSILFunction::visitBridgeObjectToWordInst(
                                             swift::BridgeObjectToWordInst *i) {
  Explosion boEx = getLoweredExplosion(i->getOperand());
  llvm::Value *val = boEx.claimNext();
  val = Builder.CreatePtrToInt(val, IGM.SizeTy);
  Explosion wordEx;
  wordEx.add(val);
  setLoweredExplosion(i, wordEx);
}

void IRGenSILFunction::visitUnconditionalCheckedCastAddrInst(
                                   swift::UnconditionalCheckedCastAddrInst *i) {
  Address dest = getLoweredAddress(i->getDest());
  Address src = getLoweredAddress(i->getSrc());
  auto consumption = i->isCopy() ? CastConsumptionKind::CopyOnSuccess
                                 : CastConsumptionKind::TakeAlways;
  emitCheckedCast(*this, src, i->getSourceFormalType(), dest,
                  i->getTargetFormalType(), consumption,
                  CheckedCastMode::Unconditional, i->getCheckedCastOptions());
}

void IRGenSILFunction::visitCheckedCastBranchInst(
                                              swift::CheckedCastBranchInst *i) {
  FailableCastResult castResult;
  Explosion ex;
  if (i->isExact()) {
    auto operand = i->getOperand();
    Explosion source = getLoweredExplosion(operand);
    castResult = emitClassIdenticalCast(*this, source.claimNext(),
                                        i->getSourceLoweredType(),
                                        i->getTargetLoweredType());
  } else {
    Explosion value = getLoweredExplosion(i->getOperand());
    emitScalarCheckedCast(*this, value,
                          i->getSourceLoweredType(),
                          i->getSourceFormalType(),
                          i->getTargetLoweredType(),
                          i->getTargetFormalType(),
                          CheckedCastMode::Conditional,
                          i->getCheckedCastOptions(),
                          ex);
    auto val = ex.claimNext();
    castResult.casted = val;
    llvm::Value *nil =
      llvm::ConstantPointerNull::get(cast<llvm::PointerType>(val->getType()));
    castResult.succeeded = Builder.CreateICmpNE(val, nil);
  }

  // Branch on the success of the cast.
  // All cast operations currently return null on failure.


  auto &successBB = getLoweredBB(i->getSuccessBB());
  llvm::Type *toTy = IGM.getTypeInfo(i->getTargetLoweredType()).getStorageType();
  if (toTy->isPointerTy())
    castResult.casted = Builder.CreateBitCast(castResult.casted, toTy);

  Builder.CreateCondBr(castResult.succeeded,
                       successBB.bb,
                       getLoweredBB(i->getFailureBB()).bb);

  // Feed the cast result into the nonnull branch.
  unsigned phiIndex = 0;
  Explosion ex2;
  ex2.add(castResult.casted);
  ex2.add(ex.claimAll());
  addIncomingExplosionToPHINodes(*this, successBB, phiIndex, ex2);
}

void IRGenSILFunction::visitCheckedCastAddrBranchInst(
                                          swift::CheckedCastAddrBranchInst *i) {
  // A test_only cast has no destination to lower or write.
  Address dest = i->hasDest() ? getLoweredAddress(i->getDest()) : Address();
  Address src = getLoweredAddress(i->getSrc());
  llvm::Value *castSucceeded =
    emitCheckedCast(*this,
                    src, i->getSourceFormalType(),
                    dest, i->getTargetFormalType(),
                    i->getConsumptionKind(), CheckedCastMode::Conditional,
                    i->getCheckedCastOptions());
  Builder.CreateCondBr(castSucceeded,
                       getLoweredBB(i->getSuccessBB()).bb,
                       getLoweredBB(i->getFailureBB()).bb);
}

void IRGenSILFunction::visitHopToExecutorInst(HopToExecutorInst *i) {
  assert(i->getTargetExecutor()->getType().getOptionalObjectType()
           .is<BuiltinExecutorType>());
  llvm::Value *resumeFn = Builder.CreateIntrinsicCall(
          llvm::Intrinsic::coro_async_resume, {});

  Explosion executor;
  getLoweredExplosion(i->getOperand(), executor);

  emitSuspensionPoint(executor, resumeFn);
}

void IRGenSILFunction::visitFunctionExtractIsolationInst(
                                              FunctionExtractIsolationInst *i) {
  Explosion fnValue;
  getLoweredExplosion(i->getFunction(), fnValue);
  assert(fnValue.size() == 2);

  // Ignore the function pointer and claim the closure value.
  (void) fnValue.claimNext();
  auto fnContext = fnValue.claimNext();

  Explosion result;
  emitExtractFunctionIsolation(*this, fnContext, result);
  setLoweredExplosion(i, result);
}

void IRGenSILFunction::visitKeyPathInst(swift::KeyPathInst *I) {
  // In embedded Swift, key paths whose pattern is fully-known at compile
  // time (no substitutions, no captured operands, only supported component
  // kinds) get emitted as immortal constant globals rather than being
  // instantiated at runtime through `swift_getKeyPath` (which isn't
  // available in embedded builds anyway).
  if (IGM.canEmitStaticKeyPathInstance(I)) {
    if (!I->needsRuntimeInstantiation()) {
      llvm::Constant *staticInstance = IGM.emitStaticKeyPathInstance(I);
      Explosion e;
      e.add(staticInstance);
      setLoweredExplosion(I, e);
      return;
    }

    // The key path captures values (subscript arguments), so it can't be a
    // shared immortal constant. Everything except those values is still known
    // at compile time, so emit a template, allocate a real refcounted instance,
    // copy the template over it, and store the captures into the argument
    // areas the template reserved.
    SmallVector<uint32_t, 2> argDataOffsets;
    llvm::Constant *templateInstance =
        IGM.emitStaticKeyPathInstance(I, &argDataOffsets);
    assert(!argDataOffsets.empty() &&
           "a capturing key path must reserve argument space");

    // The template's first word is the metadata pointer and the second is an
    // immortal refcount; `swift_allocObject` writes a real header, so copy only
    // what follows it.
    auto ptrSize = IGM.getPointerSize();
    auto headerSize = Size(2 * ptrSize.getValue());
    auto *templateGlobal = cast<llvm::GlobalVariable>(
        templateInstance->stripPointerCasts());
    auto totalSize = Size(
        IGM.DataLayout.getTypeAllocSize(templateGlobal->getValueType()));

    auto classTy = I->getStaticInstanceClassType();
    auto *metadata = IGM.getAddrOfTypeMetadata(classTy.getASTType());

    llvm::Value *instance = emitAllocObjectCall(
        llvm::ConstantExpr::getBitCast(metadata, IGM.TypeMetadataPtrTy),
        llvm::ConstantInt::get(IGM.SizeTy, totalSize.getValue()),
        llvm::ConstantInt::get(IGM.SizeTy, ptrSize.getValue() - 1),
        /*mallocTypeId=*/std::nullopt, "keypath.instance");

    llvm::Value *instanceBytes = Builder.CreateBitCast(instance, IGM.Int8PtrTy);
    llvm::Value *dst = Builder.CreateConstInBoundsGEP1_32(
        IGM.Int8Ty, instanceBytes, headerSize.getValue());
    llvm::Value *src = Builder.CreateConstInBoundsGEP1_32(
        IGM.Int8Ty, llvm::ConstantExpr::getBitCast(templateInstance,
                                                   IGM.Int8PtrTy),
        headerSize.getValue());
    Builder.CreateMemCpy(dst, llvm::MaybeAlign(ptrSize.getValue()),
                         src, llvm::MaybeAlign(ptrSize.getValue()),
                         totalSize.getValue() - headerSize.getValue());

    // Initialize each captured operand into its slot. The operands appear in
    // component order, matching the offsets the template reported.
    unsigned operandIdx = 0;
    for (uint32_t argDataOffset : argDataOffsets) {
      Size slot(argDataOffset);
      // Walk the operands belonging to this component in declaration order.
      // Each component's arguments are laid out back-to-back with their natural
      // alignment, mirroring `computeStaticKeyPathComponentLayout`.
      for (; operandIdx < I->getAllOperands().size(); ++operandIdx) {
        auto operand = I->getAllOperands()[operandIdx].get();
        auto operandTy = operand->getType();
        auto &ti = getTypeInfo(operandTy);
        auto &fixedTI = cast<FixedTypeInfo>(ti);
        slot = slot.roundUpToAlignment(fixedTI.getFixedAlignment());
        llvm::Value *slotPtr = Builder.CreateConstInBoundsGEP1_32(
            IGM.Int8Ty, instanceBytes, slot.getValue());
        auto addr = ti.getAddressForPointer(
            Builder.CreateBitCast(slotPtr, IGM.PtrTy));
        if (operandTy.isAddress()) {
          ti.initializeWithTake(*this, addr, getLoweredAddress(operand),
                                operandTy, /*isOutlined=*/false,
                                /*zeroizeIfSensitive=*/true);
        } else {
          Explosion operandValue = getLoweredExplosion(operand);
          cast<LoadableTypeInfo>(ti).initialize(*this, operandValue, addr,
                                                /*isOutlined=*/false);
        }
        slot += fixedTI.getFixedSize();
      }
    }

    Explosion e;
    e.add(Builder.CreateBitCast(instance, IGM.RefCountedPtrTy));
    setLoweredExplosion(I, e);
    return;
  }

  auto pattern = IGM.getAddrOfKeyPathPattern(I->getPattern(), I->getLoc());
  // Build up the argument vector to instantiate the pattern here.
  std::optional<StackAddress> dynamicArgsBuf;
  llvm::Value *args;
  if (!I->getSubstitutions().empty() || !I->getAllOperands().empty()) {
    auto sig = I->getPattern()->getGenericSignature();
    SubstitutionMap subs = I->getSubstitutions();

    SmallVector<GenericRequirement, 4> requirements;
    enumerateGenericSignatureRequirements(sig,
            [&](GenericRequirement reqt) { requirements.push_back(reqt); });

    llvm::Value *argsBufSize;
    llvm::Value *argsBufAlign;

    if (!I->getSubstitutions().empty()) {
      argsBufSize = llvm::ConstantInt::get(IGM.SizeTy,
                       IGM.getPointerSize().getValue() * requirements.size());
      argsBufAlign = llvm::ConstantInt::get(IGM.SizeTy,
                       IGM.getPointerAlignment().getMaskValue());
    } else {
      argsBufSize = llvm::ConstantInt::get(IGM.SizeTy, 0);
      argsBufAlign = llvm::ConstantInt::get(IGM.SizeTy, 0);
    }

    SmallVector<llvm::Value *, 4> operandOffsets;
    for (unsigned i : indices(I->getAllOperands())) {
      auto operand = I->getAllOperands()[i].get();
      auto &ti = getTypeInfo(operand->getType());
      auto ty = operand->getType();
      auto alignMask = ti.getAlignmentMask(*this, ty);
      // Round up to this operand's alignment. We can skip this for
      // the first operand unless there are generic requirements.
      if (i != 0 || !I->getSubstitutions().empty()) {
        auto notAlignMask = Builder.CreateNot(alignMask);
        argsBufSize = Builder.CreateAdd(argsBufSize, alignMask);
        argsBufSize = Builder.CreateAnd(argsBufSize, notAlignMask);
      }
      operandOffsets.push_back(argsBufSize);
      auto size = ti.getSize(*this, ty);
      argsBufSize = Builder.CreateAdd(argsBufSize, size);
      argsBufAlign = Builder.CreateOr(argsBufAlign, alignMask);
    }

    dynamicArgsBuf = emitStackAllocation(argsBufSize, Alignment(16));

    Address argsBuf = dynamicArgsBuf->getAddress();

    if (!I->getSubstitutions().empty()) {
      emitInitOfGenericRequirementsBuffer(*this, requirements, argsBuf,
                                          MetadataState::Complete, subs);
    }

    for (unsigned i : indices(I->getAllOperands())) {
      auto operand = I->getAllOperands()[i].get();
      auto &ti = getTypeInfo(operand->getType());
      auto ptr = Builder.CreateInBoundsGEP(IGM.Int8Ty, argsBuf.getAddress(),
                                           operandOffsets[i]);
      auto addr =
          ti.getAddressForPointer(Builder.CreateBitCast(ptr, IGM.PtrTy));
      if (operand->getType().isAddress()) {
        ti.initializeWithTake(*this, addr, getLoweredAddress(operand),
                              operand->getType(), false,
                              /*zeroizeIfSensitive=*/ true);
      } else {
        Explosion operandValue = getLoweredExplosion(operand);
        cast<LoadableTypeInfo>(ti).initialize(*this, operandValue, addr, false);
      }
    }
    args = argsBuf.getAddress();
  } else {
    // No arguments necessary, so the argument ought to be ignored by any
    // callbacks in the pattern.
    assert(I->getAllOperands().empty() && "indices not implemented");
    args = llvm::UndefValue::get(IGM.Int8PtrTy);
  }
  auto patternPtr = llvm::ConstantExpr::getBitCast(pattern, IGM.Int8PtrTy);
  auto call = Builder.CreateCall(IGM.getGetKeyPathFunctionPointer(),
                                 {patternPtr, args});
  call->setDoesNotThrow();

  if (dynamicArgsBuf) {
    emitStackDeallocation(*dynamicArgsBuf);
  }

  auto loweredKeyPathTy = IGM.getLoweredType(I->getKeyPathType());
  auto resultStorageTy = IGM.getTypeInfo(loweredKeyPathTy).getStorageType();

  Explosion e;
  e.add(Builder.CreateBitCast(call, resultStorageTy));
  setLoweredExplosion(I, e);
}

void IRGenSILFunction::visitUpcastInst(swift::UpcastInst *i) {
  auto toTy = getTypeInfo(i->getType()).getSchema()[0].getScalarType();
  Explosion from = getLoweredExplosion(i->getOperand());
  Explosion to;
  assert(from.size() == 1 && "class should explode to single value");
  llvm::Value *fromValue = from.claimNext();
  to.add(Builder.CreateBitCast(fromValue, toTy));
  setLoweredExplosion(i, to);
}

void IRGenSILFunction::visitIndexAddrInst(swift::IndexAddrInst *i) {
  Address base = getLoweredAddress(i->getBase());
  Explosion indexValues = getLoweredExplosion(i->getIndex());
  llvm::Value *index = indexValues.claimNext();

  auto baseTy = i->getBase()->getType();
  auto &ti = getTypeInfo(baseTy);

  Address dest = ti.indexArray(*this, base, index, baseTy);
  setLoweredAddress(i, dest);
}

void IRGenSILFunction::visitTailAddrInst(swift::TailAddrInst *i) {
  Address base = getLoweredAddress(i->getBase());
  Explosion indexValues = getLoweredExplosion(i->getIndex());
  llvm::Value *index = indexValues.claimNext();

  SILType baseTy = i->getBase()->getType();
  const TypeInfo &baseTI = getTypeInfo(baseTy);

  Address dest = baseTI.indexArray(*this, base, index, baseTy);
  const TypeInfo &TailTI = getTypeInfo(i->getTailType());
  dest = TailTI.roundUpToTypeAlignment(*this, dest, i->getTailType());
  llvm::Type *destType = TailTI.getStorageType();
  dest = Builder.CreateElementBitCast(dest, destType);
  setLoweredAddress(i, dest);
}

void IRGenSILFunction::visitIndexRawPointerInst(swift::IndexRawPointerInst *i) {
  Explosion baseValues = getLoweredExplosion(i->getBase());
  llvm::Value *base = baseValues.claimNext();

  Explosion indexValues = getLoweredExplosion(i->getIndex());
  llvm::Value *index = indexValues.claimNext();

  // We don't expose a non-inbounds GEP operation.
  llvm::Value *destValue = Builder.CreateInBoundsGEP(IGM.Int8Ty, base, index);

  Explosion result;
  result.add(destValue);
  setLoweredExplosion(i, result);
}

void IRGenSILFunction::visitInitExistentialAddrInst(swift::InitExistentialAddrInst *i) {
  Address container = getLoweredAddress(i->getOperand());
  SILType destType = i->getOperand()->getType();
  emitOpaqueExistentialContainerInit(
      *this, container, destType, i->getFormalConcreteType(),
      i->getLoweredConcreteType(), i->getConformances());
  auto srcType = i->getLoweredConcreteType();

  // Allocate a COW box for the value if necessary.
  auto *genericEnv = CurSILFn->getGenericEnvironment();
  setLoweredAddress(
      i, emitAllocateBoxedOpaqueExistentialBuffer(
             *this, destType, srcType, container, genericEnv, false));
}

void IRGenSILFunction::visitInitExistentialValueInst(
    swift::InitExistentialValueInst *i) {
  llvm_unreachable("unsupported instruction during IRGen");
}

void IRGenSILFunction::visitInitExistentialMetatypeInst(
                                              InitExistentialMetatypeInst *i) {
  Explosion metatype = getLoweredExplosion(i->getOperand());
  Explosion result;
  emitExistentialMetatypeContainer(*this,
                                   result, i->getType(),
                                   metatype.claimNext(),
                                   i->getOperand()->getType(),
                                   i->getConformances());
  setLoweredExplosion(i, result);
}

void IRGenSILFunction::visitInitExistentialRefInst(InitExistentialRefInst *i) {
  Explosion instance = getLoweredExplosion(i->getOperand());
  Explosion result;
  emitClassExistentialContainer(*this,
                               result, i->getType(),
                               instance.claimNext(),
                               i->getFormalConcreteType(),
                               i->getOperand()->getType(),
                               i->getConformances());
  setLoweredExplosion(i, result);
}

void IRGenSILFunction::visitDeinitExistentialAddrInst(
                                              swift::DeinitExistentialAddrInst *i) {
  Address container = getLoweredAddress(i->getOperand());

  // Deallocate the COW box for the value if necessary.
  emitDeallocateBoxedOpaqueExistentialBuffer(*this, i->getOperand()->getType(),
                                             container);
}

void IRGenSILFunction::visitDeinitExistentialValueInst(
    swift::DeinitExistentialValueInst *i) {
  llvm_unreachable("unsupported instruction during IRGen");
}

void IRGenSILFunction::visitOpenExistentialAddrInst(OpenExistentialAddrInst *i) {
  SILType baseTy = i->getOperand()->getType();
  Address base = getLoweredAddress(i->getOperand());

  auto openedArchetype = i->getType().castTo<ArchetypeType>();

  if (baseTy.canUseExistentialRepresentation(ExistentialRepresentation::COM)) {
    bindOpenedCOMExistentialArchetype(*this, openedArchetype);
    setLoweredAddress(i, base);
    return;
  }

  // Insert a copy of the boxed value for COW semantics if necessary.
  auto accessKind = i->getAccessKind();
  Address object = emitOpaqueBoxedExistentialProjection(
      *this, accessKind, base, baseTy, openedArchetype);

  setLoweredAddress(i, object);
}

void IRGenSILFunction::visitOpenExistentialRefInst(OpenExistentialRefInst *i) {

  SILType baseTy = i->getOperand()->getType();
  Explosion base = getLoweredExplosion(i->getOperand());
  auto openedArchetype = i->getType().castTo<ArchetypeType>();

  Explosion result;
  llvm::Value *instance
    = emitClassExistentialProjection(*this, base, baseTy, openedArchetype);
  result.add(instance);
  setLoweredExplosion(i, result);
}

void IRGenSILFunction::visitOpenCOMExistentialInst(OpenCOMExistentialInst *i) {
  bindOpenedCOMExistentialArchetype(*this,
                                    i->getType().castTo<ArchetypeType>());

  Explosion base = getLoweredExplosion(i->getOperand());

  Explosion result;
  result.add(base.claimNext());
  assert(base.empty() && "COM existential must contain exactly one pointer");
  setLoweredExplosion(i, result);
}

void IRGenSILFunction::visitOpenExistentialMetatypeInst(
                                              OpenExistentialMetatypeInst *i) {
  SILType baseTy = i->getOperand()->getType();
  Explosion base = getLoweredExplosion(i->getOperand());
  auto openedTy = i->getType().getASTType();

  llvm::Value *metatype =
    emitExistentialMetatypeProjection(*this, base, baseTy, openedTy);
  Explosion result;
  result.add(metatype);
  setLoweredExplosion(i, result);
}

void IRGenSILFunction::visitOpenExistentialValueInst(
    OpenExistentialValueInst *i) {
  llvm_unreachable("unsupported instruction during IRGen");
}

void IRGenSILFunction::visitPackLengthInst(PackLengthInst *i) {
  auto length = emitPackShapeExpression(i->getPackType());
  setLoweredSingletonExplosion(i, length);
}

void IRGenSILFunction::visitDynamicPackIndexInst(DynamicPackIndexInst *i) {
  // At the IRGen level, this is just a type change.
  auto index = getLoweredSingletonExplosion(i->getOperand());
  setLoweredSingletonExplosion(i, index);
}

void IRGenSILFunction::visitPackPackIndexInst(PackPackIndexInst *i) {
  auto startIndexOfSlice =
    emitIndexOfStructuralPackComponent(*this, i->getIndexedPackType(),
                                       i->getComponentStartIndex());
  auto indexWithinSlice =
    getLoweredSingletonExplosion(i->getSliceIndexOperand());
  auto index = Builder.CreateAdd(startIndexOfSlice, indexWithinSlice);
  setLoweredSingletonExplosion(i, index);
}

void IRGenSILFunction::visitScalarPackIndexInst(ScalarPackIndexInst *i) {
  auto index =
    emitIndexOfStructuralPackComponent(*this, i->getIndexedPackType(),
                                       i->getComponentIndex());
  setLoweredSingletonExplosion(i, index);
}

void IRGenSILFunction::visitOpenPackElementInst(swift::OpenPackElementInst *i) {
  llvm::Value *index = getLoweredSingletonExplosion(i->getIndexOperand());

  auto *env = i->getOpenedGenericEnvironment();
  bindOpenedElementArchetypesAtIndex(*this, env, index);
  // The result is just used for type dependencies.
}

void IRGenSILFunction::visitPackElementGetInst(PackElementGetInst *i) {
  Address pack = getLoweredAddress(i->getPack());
  llvm::Value *index = getLoweredSingletonExplosion(i->getIndex());

  auto elementType = i->getElementType();
  auto &elementTI = getTypeInfo(elementType);

  auto elementStorageAddr = emitStorageAddressOfPackElement(
      *this, pack, index, elementType, i->getPackType());

  assert(elementType.isAddress() &&
         i->getPackType()->isElementAddress() &&
         "direct packs not currently supported");
  auto ptr = Builder.CreateLoad(elementStorageAddr);
  auto elementAddr = elementTI.getAddressForPointer(ptr);
  setLoweredAddress(i, elementAddr);
}

void IRGenSILFunction::visitPackElementSetInst(PackElementSetInst *i) {
  Address pack = getLoweredAddress(i->getPack());
  llvm::Value *index = getLoweredSingletonExplosion(i->getIndex());

  auto elementType = i->getElementType();
  auto elementStorageAddress = emitStorageAddressOfPackElement(
      *this, pack, index, elementType, i->getPackType());

  assert(elementType.isAddress() &&
         i->getPackType()->isElementAddress() &&
         "direct packs not currently supported");
  auto elementValue = getLoweredAddress(i->getValue());
  Builder.CreateStore(elementValue.getAddress(), elementStorageAddress);
}

void IRGenSILFunction::visitTuplePackElementAddrInst(
                                                  TuplePackElementAddrInst *i) {
  if (IGM.Context.LangOpts.hasFeature(Feature::Embedded)) {
    // This should normally be caught by EmbeddedSwiftDiagnostics.
    llvm::report_fatal_error(
        "tuple_pack_element_addr unsupported in embedded Swift: tuple type "
        "metadata does not contain element offsets");
  }
  Address tuple = getLoweredAddress(i->getTuple());
  llvm::Value *index = getLoweredSingletonExplosion(i->getIndex());

  auto elementType = i->getElementType();
  auto elementAddr =
    projectTupleElementAddressByDynamicIndex(*this, tuple,
                                             i->getTuple()->getType(),
                                             index, elementType);
  setLoweredAddress(i, elementAddr);
}

void IRGenSILFunction::visitTuplePackExtractInst(TuplePackExtractInst *i) {
  llvm::report_fatal_error(
      "tuple_pack_extract not lowered by AddressLowering!?");
}

void IRGenSILFunction::visitProjectBlockStorageInst(ProjectBlockStorageInst *i){
  // TODO
  Address block = getLoweredAddress(i->getOperand());
  Address capture = projectBlockStorageCapture(*this, block,
                       i->getOperand()->getType().castTo<SILBlockStorageType>());

  setLoweredAddress(i, capture);
}

/// If the block storage initialized by the given instruction only ever holds
/// a single constant, context-free function value, return that value.
/// A block formed from such storage can be emitted as a global block.
static SILValue getConstantBlockCapture(InitBlockStorageHeaderInst *i) {
  auto *storage = dyn_cast<AllocStackInst>(i->getBlockStorage());
  if (!storage)
    return SILValue();

  // Find the single store to the capture. Anything else that could write
  // to or escape the storage prevents the optimization.
  StoreInst *captureStore = nullptr;
  for (auto *use : storage->getUses()) {
    auto *user = use->getUser();
    if (isa<InitBlockStorageHeaderInst>(user) ||
        isa<DeallocStackInst>(user) || user->isDebugInstruction())
      continue;

    auto *projection = dyn_cast<ProjectBlockStorageInst>(user);
    if (!projection)
      return SILValue();

    for (auto *projectionUse : projection->getUses()) {
      auto *projectionUser = projectionUse->getUser();
      if (isa<LoadInst>(projectionUser) ||
          isa<DestroyAddrInst>(projectionUser) ||
          projectionUser->isDebugInstruction())
        continue;

      auto *store = dyn_cast<StoreInst>(projectionUser);
      if (!store || store->getDest() != projection || captureStore)
        return SILValue();
      captureStore = store;
    }
  }

  if (!captureStore)
    return SILValue();

  // The captured value must be a reference to a function with no context.
  SILValue capture = captureStore->getSrc();
  SILValue fn = capture;
  while (auto *convert = dyn_cast<ConvertFunctionInst>(fn))
    fn = convert->getOperand();
  auto *thinToThick = dyn_cast<ThinToThickFunctionInst>(fn);
  if (!thinToThick || !isa<FunctionRefInst>(thinToThick->getCallee()))
    return SILValue();

  return capture;
}

void IRGenSILFunction::visitInitBlockStorageHeaderInst(
                                               InitBlockStorageHeaderInst *i) {
  auto addr = getLoweredAddress(i->getBlockStorage());

  // We currently only support static invoke functions.
  auto &invokeVal = getLoweredValue(i->getInvokeFunction());
  llvm::Constant *invokeFn = nullptr;
  ForeignFunctionInfo foreignInfo;
  if (invokeVal.kind != LoweredValue::Kind::FunctionPointer) {
    IGM.unimplemented(i->getLoc().getSourceLoc(),
                      "non-static block invoke function");
  } else {
    auto &fn = invokeVal.getFunctionPointer();
    invokeFn = fn.getDirectPointer();
    foreignInfo = fn.getForeignInfo();
  }

  assert(foreignInfo.ClangInfo && "no clang info for block function?");

  auto storageTy =
      i->getBlockStorage()->getType().castTo<SILBlockStorageType>();
  auto invokeTy = i->getInvokeFunction()->getType().castTo<SILFunctionType>();

  // If the block doesn't capture any context, emit it as a global block.
  if (invokeFn && canEmitGlobalBlocks(IGM)) {
    if (auto capture = getConstantBlockCapture(i)) {
      auto *block = emitGlobalBlock(
          IGM, storageTy, invokeFn, invokeTy, foreignInfo,
          emitConstantValue(IGM, capture).claimNextConstant());
      Explosion e;
      e.add(block);
      setLoweredExplosion(i, e);
      return;
    }
  }

  // Initialize the header.
  emitBlockHeader(*this, addr, storageTy, invokeFn, invokeTy, foreignInfo);

  // Cast the storage to the block type to produce the result value.
  llvm::Value *asBlock = Builder.CreateBitCast(addr.getAddress(),
                                               IGM.ObjCBlockPtrTy);
  Explosion e;
  e.add(asBlock);
  setLoweredExplosion(i, e);
}

void IRGenSILFunction::visitAllocExistentialBoxInst(AllocExistentialBoxInst *i){
  OwnedAddress boxWithAddr =
    emitBoxedExistentialContainerAllocation(*this, i->getExistentialType(),
                                            i->getFormalConcreteType(),
                                            i->getConformances());
  setLoweredBox(i, boxWithAddr);
}

void IRGenSILFunction::visitDeallocExistentialBoxInst(
                                                DeallocExistentialBoxInst *i) {
  Explosion box = getLoweredExplosion(i->getOperand());
  emitBoxedExistentialContainerDeallocation(*this, box,
                                            i->getOperand()->getType(),
                                            i->getConcreteType());
}

void IRGenSILFunction::visitOpenExistentialBoxInst(OpenExistentialBoxInst *i) {
  Explosion box = getLoweredExplosion(i->getOperand());
  auto openedArchetype = i->getType().castTo<ArchetypeType>();

  auto addr = emitOpenExistentialBox(*this, box, i->getOperand()->getType(),
                                     openedArchetype);
  setLoweredAddress(i, addr);
}

void IRGenSILFunction::visitOpenExistentialBoxValueInst(
  OpenExistentialBoxValueInst *i) {
  llvm_unreachable("unsupported instruction during IRGen");
}

void
IRGenSILFunction::visitProjectExistentialBoxInst(ProjectExistentialBoxInst *i) {
  const LoweredValue &val = getLoweredValue(i->getOperand());
  if (val.isBoxWithAddress()) {
    // The operand is an alloc_existential_box.
    // We can directly reuse the address.
    setLoweredAddress(i, val.getAddressOfBox());
  } else {
    Explosion box = getLoweredExplosion(i->getOperand());
    auto caddr = emitBoxedExistentialProjection(*this, box,
                                                i->getOperand()->getType(),
                                                i->getType().getASTType());
    setLoweredAddress(i, caddr.getAddress());
  }
}

void IRGenSILFunction::visitWitnessMethodInst(swift::WitnessMethodInst *i) {
  CanType baseTy = i->getLookupType();
  ProtocolConformanceRef conformance = i->getConformance();
  SILDeclRef member = i->getMember();
  PrettyStackTraceSILDeclRef entry("lowering use of witness method", member);

  auto fnType = IGM.getSILTypes().getConstantFunctionType(
      IGM.getMaximalTypeExpansionContext(), member);

  assert(member.requiresNewWitnessTableEntry());

  bool shouldUseDispatchThunk = false;
  if (IGM.isResilient(conformance.getProtocol(), ResilienceExpansion::Maximal)) {
    shouldUseDispatchThunk = true;
  } else if (IGM.getOptions().WitnessMethodElimination) {
    // For WME, use a thunk if the target protocol is defined in another module.
    // This way, we guarantee all wmethod call sites are visible to the LLVM VFE
    // optimization in GlobalDCE.
    auto protoDecl = cast<ProtocolDecl>(member.getDecl()->getDeclContext());
    shouldUseDispatchThunk = protoDecl->getModuleContext() != IGM.getSwiftModule();
  }

  if (shouldUseDispatchThunk) {
    llvm::Constant *fnPtr = IGM.getAddrOfDispatchThunk(member, NotForDefinition);
    llvm::Constant *secondaryValue = nullptr;

    if (fnType->isAsync()) {
      secondaryValue = fnPtr;
      auto *fnPtrType = fnPtr->getType();
      fnPtr = IGM.getAddrOfAsyncFunctionPointer(
          LinkEntity::forDispatchThunk(member));
      fnPtr = llvm::ConstantExpr::getBitCast(fnPtr, fnPtrType);
    } else if (fnType->isCalleeAllocatedCoroutine()) {
      secondaryValue = fnPtr;
      auto *fnPtrType = fnPtr->getType();
      fnPtr = IGM.getAddrOfCoroFunctionPointer(
          LinkEntity::forDispatchThunk(member));
      fnPtr = llvm::ConstantExpr::getBitCast(fnPtr, fnPtrType);
    }

    auto sig = IGM.getSignature(fnType);
    auto fn = FunctionPointer::forDirect(fnType, fnPtr, secondaryValue, sig, true);

    setLoweredFunctionPointer(i, fn);
    return;
  }

  // It would be nice if this weren't discarded.
  llvm::Value *baseMetadataCache = nullptr;

  auto fn = emitWitnessMethodValue(*this, baseTy, &baseMetadataCache, member,
                                   conformance);

  setLoweredFunctionPointer(i, fn);
}

void IRGenSILFunction::visitCopyAddrInst(swift::CopyAddrInst *i) {
  SILType addrTy = i->getSrc()->getType();
  const TypeInfo &addrTI = getTypeInfo(addrTy);
  Address src = getLoweredAddress(i->getSrc());
  // See whether we have a deferred fixed-size buffer initialization.
  auto &loweredDest = getLoweredValue(i->getDest());
  Address dest = loweredDest.getAnyAddress();
  if (i->isInitializationOfDest()) {
    if (i->isTakeOfSrc()) {
      addrTI.initializeWithTake(*this, dest, src, addrTy, false,
                                /*zeroizeIfSensitive=*/ true);
    } else {
      addrTI.initializeWithCopy(*this, dest, src, addrTy, false);
    }
  } else {
    if (i->isTakeOfSrc()) {
      addrTI.assignWithTake(*this, dest, src, addrTy, false);
    } else {
      addrTI.assignWithCopy(*this, dest, src, addrTy, false);
    }
  }
}

void IRGenSILFunction::visitExplicitCopyAddrInst(
    swift::ExplicitCopyAddrInst *i) {
  SILType addrTy = i->getSrc()->getType();
  const TypeInfo &addrTI = getTypeInfo(addrTy);
  Address src = getLoweredAddress(i->getSrc());
  // See whether we have a deferred fixed-size buffer initialization.
  auto &loweredDest = getLoweredValue(i->getDest());
  Address dest = loweredDest.getAnyAddress();
  if (i->isInitializationOfDest()) {
    if (i->isTakeOfSrc()) {
      addrTI.initializeWithTake(*this, dest, src, addrTy, false,
                                /*zeroizeIfSensitive=*/ true);
    } else {
      addrTI.initializeWithCopy(*this, dest, src, addrTy, false);
    }
  } else {
    if (i->isTakeOfSrc()) {
      addrTI.assignWithTake(*this, dest, src, addrTy, false);
    } else {
      addrTI.assignWithCopy(*this, dest, src, addrTy, false);
    }
  }
}

// bind_memory and rebind_memory are no-ops because Swift TBAA info is not
// lowered to LLVM IR TBAA, and the output token is ignored except for
// verification.
void IRGenSILFunction::visitBindMemoryInst(swift::BindMemoryInst *i) {
  LoweredValue &token = getUndefLoweredValue(i->getType());
  setLoweredValue(i, std::move(token));
}

void IRGenSILFunction::visitRebindMemoryInst(swift::RebindMemoryInst *i) {
  LoweredValue &token = getUndefLoweredValue(i->getType());
  setLoweredValue(i, std::move(token));
}

void IRGenSILFunction::visitDestroyAddrInst(swift::DestroyAddrInst *i) {
  SILType addrTy = i->getOperand()->getType();
  const TypeInfo &addrTI = getTypeInfo(addrTy);

  Address base = getLoweredAddress(i->getOperand());
  addrTI.destroy(*this, base, addrTy, false /*isOutlined*/);
}

void IRGenSILFunction::visitCondFailInst(swift::CondFailInst *i) {
  Explosion e = getLoweredExplosion(i->getOperand());
  llvm::Value *cond = e.claimNext();
  emitConditionalTrap(cond, i->getMessage(), i->getDebugScope());
}

void IRGenSILFunction::visitIncrementProfilerCounterInst(
    IncrementProfilerCounterInst *i) {
  // If we import profiling intrinsics from a swift module but profiling is
  // not enabled, ignore the increment.
  if (!getSILModule().getOptions().GenerateProfile)
    return;

  // Retrieve the global variable that stores the PGO function name, creating it
  // if needed.
  auto funcName = i->getPGOFuncName();
  auto varLinkage = llvm::GlobalValue::LinkOnceAnyLinkage;
  auto *nameVar = IGM.Module.getNamedGlobal(
      llvm::getPGOFuncNameVarName(funcName, varLinkage));
  if (!nameVar)
    nameVar = llvm::createPGOFuncNameVar(IGM.Module, varLinkage, funcName);

  // We need to GEP the function name global to point to the first character of
  // the string.
  llvm::SmallVector<llvm::Value *, 2> indices;
  indices.append(2, llvm::ConstantInt::get(IGM.SizeTy, 0));
  auto *nameGEP = llvm::ConstantExpr::getGetElementPtr(
      nameVar->getValueType(), nameVar, llvm::ArrayRef(indices));

  // Emit the call to the 'llvm.instrprof.increment' LLVM intrinsic.
  llvm::Value *args[] = {
    nameGEP,
    llvm::ConstantInt::get(IGM.Int64Ty, i->getPGOFuncHash()),
    llvm::ConstantInt::get(IGM.Int32Ty, i->getNumCounters()),
    llvm::ConstantInt::get(IGM.Int32Ty, i->getCounterIndex())
  };
  Builder.CreateIntrinsicCall(llvm::Intrinsic::instrprof_increment, args);
}

void IRGenSILFunction::visitSuperMethodInst(swift::SuperMethodInst *i) {
  assert(!i->getMember().isForeign);

  auto base = getLoweredExplosion(i->getOperand());
  auto baseType = i->getOperand()->getType();
  llvm::Value *baseValue = base.claimNext();

  auto method = i->getMember().getOverriddenVTableEntry();
  PrettyStackTraceSILDeclRef entry("lowering super call to", method);
  auto methodType = i->getType().castTo<SILFunctionType>();

  auto *classDecl = cast<ClassDecl>(method.getDecl()->getDeclContext());

  // If the class defining the vtable entry is resilient, we cannot assume
  // its offset since methods can be re-ordered resiliently. Instead, we call
  // the class method lookup function, passing in a reference to the
  // method descriptor.
  if (IGM.hasResilientMetadata(classDecl, ResilienceExpansion::Maximal)) {
    // Load the superclass of the static type of the 'self' value.
    llvm::Value *superMetadata;
    auto instanceTy = CanType(baseType.getASTType()->getMetatypeInstanceType());
    if (!IGM.hasResilientMetadata(instanceTy.getClassDecl(),
                                  ResilienceExpansion::Maximal)) {
      // It's still possible that the static type of 'self' is not resilient, in
      // which case we can assume its superclass.
      //
      // An example is the following hierarchy, where ModuleA is resilient and
      // we're inside ModuleB:
      //
      // ModuleA.Base <-- defines method
      // |
      // \- ModuleB.Middle
      //    |
      //    \- ModuleB.Derived <-- static type of 'self'
      //
      // It's OK to know that the superclass of Derived is Middle, but the
      // method requires using a resilient access pattern.
      auto superTy = instanceTy->getSuperclass();
      superMetadata = emitClassHeapMetadataRef(*this, superTy->getCanonicalType(),
                                               MetadataValueType::TypeMetadata,
                                               MetadataState::Complete);
    } else {
      // Otherwise, we're in the most general case; the superclass might change,
      // so we have to load it dynamically from the metadata of the static type
      // of 'self'.
      auto *metadata = emitClassHeapMetadataRef(*this, instanceTy,
                                                MetadataValueType::TypeMetadata,
                                                MetadataState::Complete);

      auto superField = emitAddressOfSuperclassRefInClassMetadata(*this, metadata);
      superMetadata = Builder.CreateLoad(superField);
    }

    // Get the method descriptor.
    auto *methodDescriptor =
      IGM.getAddrOfMethodDescriptor(method, NotForDefinition);

    // Get the method lookup function for the class defining the method.
    auto *lookupFn = IGM.getAddrOfMethodLookupFunction(classDecl,
                                                       NotForDefinition);

    // Call the lookup function.
    llvm::Value *fnPtr =
        Builder.CreateCall(lookupFn->getFunctionType(), lookupFn,
                           {superMetadata, methodDescriptor});

    // The function returns an i8*; cast it to the correct type.
    auto sig = IGM.getSignature(methodType);
    fnPtr = Builder.CreateBitCast(fnPtr, IGM.PtrTy);

    auto &schema = methodType->isAsync()
                       ? getOptions().PointerAuth.AsyncSwiftClassMethodPointers
                   : methodType->isCalleeAllocatedCoroutine()
                       ? getOptions().PointerAuth.CoroSwiftClassMethodPointers
                       : getOptions().PointerAuth.SwiftClassMethodPointers;
    auto authInfo =
      PointerAuthInfo::emit(*this, schema, /*storageAddress=*/nullptr, method);

    auto fn = FunctionPointer::createSigned(methodType, fnPtr, authInfo, sig, true);

    setLoweredFunctionPointer(i, fn);
    return;
  }

  // Non-resilient case.

  auto fn =
      emitVirtualMethodValue(*this, baseValue, baseType, method, methodType,
                             /*useSuperVTable*/ true);

  setLoweredFunctionPointer(i, fn);
}

void IRGenSILFunction::visitObjCSuperMethodInst(swift::ObjCSuperMethodInst *i) {
  assert(i->getMember().isForeign);
  setLoweredObjCMethodBounded(i, i->getMember(),
                              i->getOperand()->getType(),
                              /*startAtSuper=*/true);
}

bool IRGenSILFunction::shouldUseDispatchThunk(SILDeclRef method) {
  AccessLevel methodAccess = method.getDecl()->getEffectiveAccess();
  auto *classDecl = cast<ClassDecl>(method.getDecl()->getDeclContext());
  bool shouldUseDispatchThunk = false;
  bool isResilient =
      IGM.hasResilientMetadata(classDecl, ResilienceExpansion::Maximal);
  bool inDebugger = classDecl->getASTContext().LangOpts.DebuggerSupport;
  bool shouldUseDispatchThunkIfInDebugger = false;
  if (inDebugger && isResilient) {
    // Because typechecking for the debugger has more lax rules, check the
    // access level of the method to decide whether to use a dispatch thunk for
    // the debugger.
    shouldUseDispatchThunkIfInDebugger = methodAccess >= AccessLevel::Public;

    // This is only legal if the method actually has a vtable.
    auto hasVtable =
        IGM.getClassMetadataLayout(classDecl).getStoredMethodInfoIfPresent(
            method);
    shouldUseDispatchThunkIfInDebugger |= !hasVtable;
  }
  if (isResilient && (!inDebugger || shouldUseDispatchThunkIfInDebugger)) {
    shouldUseDispatchThunk = true;
  } else if (IGM.getOptions().VirtualFunctionElimination) {
    // For VFE, use a thunk if the target class is in another module. This
    // enables VFE (which scans function bodies for used type identifiers) to
    // work across modules by relying on:
    //
    // (1) virtual call sites are in thunks in the same module as the class,
    //     therefore they are always visible to VFE,
    // (2) if a thunk symbol is unused by any other module, we can safely
    //     eliminate it.
    //
    // See the virtual-function-elimination-two-modules.swift testcase for an
    // example of how cross-module VFE can be effectively used.
    shouldUseDispatchThunk =
        classDecl->getModuleContext() != IGM.getSwiftModule();
  }
  return shouldUseDispatchThunk;
}

void IRGenSILFunction::visitClassMethodInst(swift::ClassMethodInst *i) {
  assert(!i->getMember().isForeign);

  Explosion base = getLoweredExplosion(i->getOperand());
  llvm::Value *baseValue = base.claimNext();

  SILDeclRef method = i->getMember().getOverriddenVTableEntry();
  PrettyStackTraceSILDeclRef entry("lowering class method call to", method);

  auto methodType = i->getType().castTo<SILFunctionType>();
  if (shouldUseDispatchThunk(method)) {
    llvm::Constant *fnPtr =
        IGM.getAddrOfDispatchThunk(method, NotForDefinition);

    if (methodType->isAsync()) {
      auto *fnPtrType = fnPtr->getType();
      fnPtr = IGM.getAddrOfAsyncFunctionPointer(
          LinkEntity::forDispatchThunk(method));
      fnPtr = llvm::ConstantExpr::getBitCast(fnPtr, fnPtrType);
    } else if (methodType->isCalleeAllocatedCoroutine()) {
      auto *fnPtrType = fnPtr->getType();
      fnPtr = IGM.getAddrOfCoroFunctionPointer(
          LinkEntity::forDispatchThunk(method));
      fnPtr = llvm::ConstantExpr::getBitCast(fnPtr, fnPtrType);
    }

    auto fnType = IGM.getSILTypes().getConstantFunctionType(
      IGM.getMaximalTypeExpansionContext(), method);
    auto sig = IGM.getSignature(fnType);
    auto fn = FunctionPointer::createUnsigned(methodType, fnPtr, sig, true);

    setLoweredFunctionPointer(i, fn);
    return;
  }

  // For Swift classes, get the method implementation from the vtable.
  // FIXME: better explosion kind, map as static.
  FunctionPointer fn = emitVirtualMethodValue(
      *this, baseValue, i->getOperand()->getType(), method, methodType,
      /*useSuperVTable*/ false);

  setLoweredFunctionPointer(i, fn);
}

void IRGenSILFunction::visitObjCMethodInst(swift::ObjCMethodInst *i) {
  // For Objective-C classes we need to arrange for a msgSend
  // to happen when the method is called.
  assert(i->getMember().isForeign);
  setLoweredObjCMethod(i, i->getMember());
}

namespace {
class COMMethodSlotVisitor final
    : public SILWitnessVisitor<COMMethodSlotVisitor> {
  SILDeclRef Target;
  // `QueryInterface`, `AddRef`, `Release` are the common prefix for every COM
  // interface vtable.
  unsigned NextSlot = 3;
  std::optional<unsigned> TargetSlot;
  bool HasMissingRequirement = false;

public:
  explicit COMMethodSlotVisitor(SILDeclRef target) : Target(target) {}

  void addProtocolConformanceDescriptor() {}
  void addOutOfLineBaseProtocol(ProtocolDecl *) {}
  void addAssociatedType(AssociatedTypeDecl *) {}
  void addAssociatedConformance(AssociatedConformance) {}

  void addMethod(SILDeclRef method) {
    // Swift's synthesized coroutine accessors are not foreign entry points.
    if (auto *accessor = dyn_cast<AccessorDecl>(method.getDecl())) {
      if (!accessor->isGetterOrSetter())
        return;
    }
    if (method == Target)
      TargetSlot = NextSlot;
    ++NextSlot;
  }
  void addPlaceholder(MissingMemberDecl *) { HasMissingRequirement = true; }

  std::optional<unsigned> getTargetSlot() const {
    return HasMissingRequirement ? std::nullopt : TargetSlot;
  }
};
} // namespace

void IRGenSILFunction::visitCOMMethodInst(swift::COMMethodInst *i) {
  SILDeclRef member = i->getMember();
  auto *protocol = cast<ProtocolDecl>(member.getDecl()->getDeclContext());
  auto *hierarchy = protocol->getCOMInterfaceHierarchy();
  assert(hierarchy && !hierarchy->isInvalid());

  COMMethodSlotVisitor visitor(member);
  for (auto *interface : hierarchy->getABIChain())
    visitor.visitProtocolDecl(interface);

  auto index = visitor.getTargetSlot();
  if (!index)
    IGM.fatal_unimplemented(
        i->getLoc().getSourceLoc(),
        "COM method without a complete foreign interface layout");

  llvm::Value *interface;
  if (i->getOperand()->getType().isAddress()) {
    Address storage(getLoweredAddress(i->getOperand()).getAddress(),
                    IGM.Int8PtrTy, IGM.getPointerAlignment());
    interface = Builder.CreateLoad(storage, "com.interface");
  } else {
    interface = getLoweredSingletonExplosion(i->getOperand());
  }
  auto type = i->getOperand()->getType().getASTType();
  if (type->is<ArchetypeType>() && !type->is<ExistentialArchetypeType>())
    interface =
        emitGenericCOMInterfaceProjection(*this, interface, type, protocol);

  Address pUnk(interface, IGM.Int8PtrTy, IGM.getPointerAlignment());
  auto *vtable = Builder.CreateLoad(pUnk, "com.vtable");
  Address lpVtbl(vtable, IGM.Int8PtrTy, IGM.getPointerAlignment());
  auto slot = Builder.CreateConstArrayGEP(lpVtbl, *index, IGM.getPointerSize(),
                                          "com.method.slot");
  auto *method = Builder.CreateLoad(slot, "com.method");

  auto FTy = i->getType().castTo<SILFunctionType>();
  auto signature = IGM.getSignature(FTy);
  auto function = FunctionPointer::createUnsigned(
      FunctionPointer::Kind::Function, method, signature);
  setLoweredFunctionPointer(i, function);
}

void IRGenSILFunction::visitGetAsyncContinuationInst(
    GetAsyncContinuationInst *i) {
  Explosion out;
  emitGetAsyncContinuation(i->getLoweredResumeType(), Address(), out,
                           i->throws());
  setLoweredExplosion(i, out);
}

void IRGenSILFunction::visitGetAsyncContinuationAddrInst(
    GetAsyncContinuationAddrInst *i) {
  auto resultAddr = getLoweredAddress(i->getOperand());
  Explosion out;
  emitGetAsyncContinuation(i->getLoweredResumeType(), resultAddr, out,
                           i->throws());
  setLoweredExplosion(i, out);
}

void IRGenSILFunction::visitAwaitAsyncContinuationInst(
    AwaitAsyncContinuationInst *i) {
  // getSplitContinuationAddr binds a continuation created in another frame
  // to this one, so the suspension is set up from its operands rather than from
  // a get_async_continuation in this frame.
  auto *splitGet = dyn_cast<BuiltinInst>(i->getOperand());
  if (splitGet && splitGet->getBuiltinInfo().ID ==
                      BuiltinValueKind::GetSplitContinuationAddr) {
    llvm::Value *continuation =
        getLoweredSingletonExplosion(splitGet->getArguments()[0]);
    Address resumeBuffer = getLoweredAddress(splitGet->getArguments()[1]);
    SILType resumeTy = splitGet->getArguments()[1]->getType().getObjectType();
    Address errorBuffer = getLoweredAddress(splitGet->getArguments()[2]);
    SILType errorTy = splitGet->getArguments()[2]->getType().getObjectType();

    // Each handler is an optional closure. A handler that is known statically
    // to be nil or not is peepholed.
    SILValue cancellationValue = splitGet->getArguments()[3];
    SILValue escalationValue = splitGet->getArguments()[4];
    OptionalExplosion cancellation =
        getLoweredOptionalExplosion(cancellationValue);
    OptionalExplosion escalation = getLoweredOptionalExplosion(escalationValue);

    // The value and the error are delivered into buffers, so neither successor
    // takes arguments and there is nothing to add to their PHI nodes.
    auto *normalDestBB = getLoweredBB(i->getResumeBB()).bb;
    auto *errorDestBB =
        i->getErrorBB() ? getLoweredBB(i->getErrorBB()).bb : nullptr;
    emitAwaitSplitContinuation(continuation, cancellation,
                               cancellationValue->getType(), escalation,
                               escalationValue->getType(), resumeBuffer,
                               resumeTy, errorBuffer, errorTy, normalDestBB,
                               errorDestBB);
    return;
  }

  Explosion resumeResult;

  bool isIndirect = i->getResumeBB()->args_empty();
  SILType resumeTy;
  if (!isIndirect)
    resumeTy = (*i->getResumeBB()->args_begin())->getType();

  auto &normalDest = getLoweredBB(i->getResumeBB());
  auto *normalDestBB = normalDest.bb;

  bool hasError = i->getErrorBB() != nullptr;
  auto *errorDestBB = hasError ? getLoweredBB(i->getErrorBB()).bb : nullptr;
  auto *errorPhi = hasError ? getLoweredBB(i->getErrorBB()).phis[0] : nullptr;
  assert(!hasError || getLoweredBB(i->getErrorBB()).phis.size() == 1 &&
                          "error basic block should only expect one value");

  emitAwaitAsyncContinuation(resumeTy, isIndirect, resumeResult,
                             normalDestBB, errorPhi, errorDestBB);
  if (!isIndirect) {
    unsigned firstIndex = 0;
    addIncomingExplosionToPHINodes(*this, normalDest, firstIndex, resumeResult);
    assert(firstIndex == normalDest.phis.size());
  }
}

void IRGenSILFunction::visitTypeValueInst(TypeValueInst *i) {
  auto value = emitValueGenericRef(i->getParamType());
  setLoweredSingletonExplosion(i, value);
}
