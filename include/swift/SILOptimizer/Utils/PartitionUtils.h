//===--- PartitionUtils.h -------------------------------------------------===//
//
// This source file is part of the Swift.org open source project
//
// Copyright (c) 2014 - 2023 Apple Inc. and the Swift project authors
// Licensed under Apache License v2.0 with Runtime Library Exception
//
// See https://swift.org/LICENSE.txt for license information
// See https://swift.org/CONTRIBUTORS.txt for the list of Swift project authors
//
//===----------------------------------------------------------------------===//

#ifndef SWIFT_SILOPTIMIZER_UTILS_PARTITIONUTILS_H
#define SWIFT_SILOPTIMIZER_UTILS_PARTITIONUTILS_H

#include "swift/Basic/Defer.h"
#include "swift/Basic/ImmutablePointerSet.h"
#include "swift/Basic/LLVM.h"
#include "swift/SIL/SILFunction.h"
#include "swift/SIL/SILInstruction.h"
#include "swift/SILOptimizer/Utils/InstOptUtils.h"
#include "swift/SILOptimizer/Utils/RegionIsolation.h"
#include "swift/SILOptimizer/Utils/SILIsolationInfo.h"

#include "llvm/ADT/MapVector.h"
#include "llvm/ADT/STLExtras.h"
#include "llvm/ADT/SmallVector.h"
#include "llvm/Support/Debug.h"

#include <variant>

namespace swift {

namespace PartitionPrimitives {

struct Element {
  unsigned num;

  explicit Element(int num) : num(num) {}

  bool operator==(const Element &other) const { return num == other.num; }
  bool operator<(const Element &other) const { return num < other.num; }

  operator unsigned() const { return num; }
};

struct Region {
  unsigned num;

  explicit Region(unsigned num) : num(num) {}

  bool operator==(const Region &other) const { return num == other.num; }
  bool operator<(const Region &other) const { return num < other.num; }

  operator unsigned() const { return num; }
};

} // namespace PartitionPrimitives

} // namespace swift

namespace llvm {

template <>
struct DenseMapInfo<swift::PartitionPrimitives::Element> {
  using Element = swift::PartitionPrimitives::Element;

  static unsigned getHashValue(Element element) {
    return DenseMapInfo<unsigned>::getHashValue(element);
  }
  static bool isEqual(Element LHS, Element RHS) { return LHS == RHS; }
};

template <>
struct DenseMapInfo<swift::PartitionPrimitives::Region> {
  using Region = swift::PartitionPrimitives::Region;

  static unsigned getHashValue(Region region) {
    return DenseMapInfo<unsigned>::getHashValue(region);
  }
  static bool isEqual(Region LHS, Region RHS) { return LHS == RHS; }
};

} // namespace llvm

namespace swift {

class Partition;
class SendingOperandToStateMap;
class RegionAnalysisValueMap;

enum class RegionMergeReason : uint8_t {
  Unknown = 0,

  /// We are assigning src into dst but since src can not be overwritten
  /// completely, we have to merge the whole region of src into dst
  /// region. E.x.: a MainActor isolated struct with multiple fields where a
  /// task-isolated value is merged into one of those fields.
  Assign = 1,

  /// dstRegionElt is a fake value used by an instruction without a result to
  /// introduce ActorIsolation into a region of one of its
  /// parameters. srcRegionElt is a value that is in a region with some other
  /// incompatible isolation.
  ///
  /// E.x.:
  ///
  /// 1. Passing a task-isolated value to a MainActor isolated function that
  /// does not have a result. In this case, the MainActor isolated function will
  /// create a dstRegionElt that is an ActorIntroducingInst and merge it into
  /// its operand's regions causing the error.
  ///
  /// 2. Casting a value using checked_cast_br_addr to a protocol that is
  /// potentially an isolated conformance to a value with a conflicting
  /// isolation.
  ActorIntroducingInst = 2,

  /// Regions are being merged as a result of capturing values in a
  /// nonisolated closure. This occurs when a closure with no isolation
  /// captures multiple values from different isolation domains.
  ///
  /// E.x.: A nonisolated closure capturing both a MainActor isolated value
  /// and a task-isolated value.
  NonisolatedClosure = 3,

  /// Regions are being merged due to passing values to a compiler builtin
  /// operation. Builtins do not cross isolation boundaries, so their operands
  /// must be in compatible regions.
  ///
  /// E.x.: Passing values with incompatible isolation to a builtin operation.
  Builtin = 4,

  /// Regions are being merged due to calling a nonisolated function.
  /// Nonisolated functions do not establish isolation boundaries, so their
  /// parameters are merged with the result region.
  ///
  /// E.x.: Passing multiple arguments with incompatible isolation to a
  /// nonisolated function.
  NonisolatedFunction = 5,

  /// Regions are being merged since we are performing some sort of cast. The
  /// cast could result in a merge failure if the cast results in a value
  /// isolated to an isolated conformance and the isolated conformance conflicts
  /// with the isolation of the input value.
  Cast = 6,

  First = Assign,
  Last = Cast,
};

/// A feature of a region that can be used to associate some semantic
/// information with an individual region and propagate that through
/// any of the region manipulation operations.
enum class RegionFeature : uint8_t {
  /// The region was formed by merging the region of a called closure (i.e. its
  /// captures) with the regions of the call's non-'sending' arguments and
  /// results.
  ///
  /// Errors about such regions are downgraded to warnings in modules that the
  /// DowngradeClosureCalleeRegionErrors blocklist action applies to.
  ClosureCalleeMerge = 0x1,
};

using RegionFeatures = OptionSet<RegionFeature>;

/// Print \p features as a comma separated list.
void printRegionFeatures(llvm::raw_ostream &os, RegionFeatures features);

/// The representative value of the equivalence class that makes up a tracked
/// value.
///
/// We model the following value kinds:
///
/// 1. SILValue: a normal value. Can be object or memory. If memory, represents
/// a value stored in that memory.
///
/// 2. SILInstruction *: A "fake" actor-isolated values that we inject into the
/// regions of values that become merged into an actor by calling an actor
/// isolated function that does not have any non-Sendable results. This results
/// in us having no value to use to inject the actor-isolatedness into the
/// region. So we use a "fake" value to do so. We identify it with the
/// instruction so we have a unique representation of it.
///
/// 3. Operand *: A value that was previously in a piece of memory but was
/// assigned over. We do not want to drop that the given value was already in
/// that piece of memory since otherwise we could lose that a region was actor
/// isolated or task isolated. We use the operand of the assign that overwrites
/// the value to uniquely identify the value in our data structures to ensure
/// that we distinguish in between the values stored in a piece of memory that
/// is overwritten multiple times. Example:
///
///   %0 = alloc_stack
///   ...
///   // Represent original value as the dest operand of
///   // the assign (the operand referencing %0)....
///   store %1 to [assign] %0
///   ...
///   // So we can distinguish it from this subsequent assignment.
///   store %2 to [assign] %0
class RepresentativeValue {
  friend llvm::DenseMapInfo<RepresentativeValue>;

  using InnerType = PointerUnion<SILValue, SILInstruction *, Operand *>;

  /// If this is set to a SILValue then it is the actual represented value. If
  /// it is set to a SILInstruction, then this is a "fake" representative value
  /// used to inject actor isolation. The instruction stored is the
  /// instruction that introduced the actor isolation.
  InnerType value;

public:
  RepresentativeValue() : value() {}
  RepresentativeValue(SILValue value) : value(value) {}
  RepresentativeValue(SILInstruction *actorRegionInst)
      : value(actorRegionInst) {}
  RepresentativeValue(Operand *memoryAssignment) : value(memoryAssignment) {}

  operator bool() const { return bool(value); }

  void print(llvm::raw_ostream &os) const {
    if (auto *inst = dyn_cast<SILInstruction *>(value)) {
      os << "ActorRegionIntroducingInst: " << *inst;
      return;
    }

    if (auto *op = dyn_cast<Operand *>(value)) {
      os << "Value from Overwritten Memory. Op Num: " << op->getOperandNumber()
         << ". User: " << *op->getUser();
      return;
    }

    os << *cast<SILValue>(value);
  }

  SILValue getValue() const { return cast<SILValue>(value); }
  SILValue maybeGetValue() const {
    return dyn_cast_if_present<SILValue>(value);
  }
  bool hasRegionIntroducingInst() const { return isa<SILInstruction *>(value); }
  SILInstruction *getActorRegionIntroducingInst() const {
    return cast<SILInstruction *>(value);
  }
  Operand *getOperand() const { return cast<Operand *>(value); }
  Operand *maybeGetOperand() const {
    return dyn_cast_if_present<Operand *>(value);
  }

  bool operator==(SILValue other) const {
    if (hasRegionIntroducingInst())
      return false;
    if (maybeGetOperand())
      return false;
    return getValue() == other;
  }

  SWIFT_DEBUG_DUMP { print(llvm::dbgs()); }

private:
  RepresentativeValue(InnerType value) : value(value) {}
};

/// A persistent data structure that is used to "rewind" partition history so
/// that we can discover when values become part of the same region.
///
/// NOTE: This does not track whether or not values are sent. This is
/// because from the perspective of determining when two values become part of
/// the same region, that information is not important. To unroll history, a
/// Partition must have no sends to use this. NOTE: There is a method that
/// takes a Partition and produces a new Partition that does not have any
/// sends.
///
/// Recording is opt-in per function. Only one client rewinds this history --
/// the isolation-history notes on a sent-non-Sendable error -- and those notes
/// are off unless the function asks for them (\c
/// swift::shouldEmitIsolationHistoryFor). Recording anyway would push a node
/// per PartitionOp per dataflow iteration for every function the region
/// analysis runs on, so a Factory built with recording off makes every push a
/// no-op and the history stays empty. Anything that rewinds asserts that
/// recording was on, so the two gates cannot silently drift apart.
class IsolationHistory {
public:
  class Factory;
  class Node;

private:
  using Element = PartitionPrimitives::Element;
  using Region = PartitionPrimitives::Region;

  // TODO: This shouldn't need to be a friend.
  friend class Partition;
  friend SendingOperandToStateMap;

  /// First node in the immutable linked list.
  Node *head = nullptr;
  Factory *factory = nullptr;

  IsolationHistory(Factory *factory) : head(nullptr), factory(factory) {}

public:
  IsolationHistory(const IsolationHistory &otherIsolation)
      : head(otherIsolation.head), factory(otherIsolation.factory) {}

  IsolationHistory &operator=(const IsolationHistory &otherIsolation) {
    assert(factory == otherIsolation.factory);
    head = otherIsolation.head;
    return *this;
  }

  Node *getHead() const { return head; }

  /// True when the Factory backing this history records nodes. Every push is a
  /// no-op when this is false.
  bool isEnabled() const;

  /// Push a node that signals the end of a new sequence of history nodes that
  /// should execute together. Must be explicitly ended by a push sequence
  /// end. Is non-rentrant, so one cannot have multiple sequence starts.
  ///
  /// \p loc the SILLocation that identifies the instruction that the "package"
  /// of history nodes that this sequence boundary ends is associated with.
  ///
  /// \p inst the instruction whose PartitionOp produced that package, when the
  /// boundary is pushed on behalf of one. Retained so that a client rewinding
  /// the history can report which instruction it is undoing.
  Node *pushHistorySequenceBoundary(SILLocation loc,
                                    SILInstruction *inst = nullptr);

  /// Push onto the history list that \p value should be added into its own
  /// independent region.
  Node *pushNewElementRegion(Element element);

  /// Push onto the history that \p value should be removed from a region and
  /// that element is the last element in that region (so the region is empty
  /// afterwards).
  void pushRemoveLastElementFromRegion(Element element);

  /// Push onto the history that \p element should be removed from a region that
  /// contains \p otherElementInOldRegion.
  void pushRemoveElementFromRegion(Element otherElementInOldRegion,
                                   Element element);

  /// NOTE: Assumes that \p elementInNewRegion and \p elementInOldRegion are not
  /// in the same region.
  ///
  /// \arg elementInNewRegion the element that defines the region that
  /// elementInOldRegion and otherElementsInOldRegion were merged into.
  ///
  /// \arg elementInOldRegion the element in the old region that was actually
  /// said to be merged by the merge operation.
  ///
  /// \arg otherElementsInOldRegion the other elements in the old region that
  /// were updated to be in the new region. Importantly these were not actually
  /// used as the merge operand.
  void pushMergeElementRegions(Element elementInNewRegion,
                               Element elementInOldRegion,
                               ArrayRef<Element> otherElementsInOldRegion);

  /// Assign \p elementToMerge's region to \p elementToMergeInto's region.
  void pushAssignElementRegions(Element elementToMergeInto,
                                Element elementToMerge);

  /// Push a CFG history join recording that \p predBlock's exit partition was
  /// merged into this history at a control-flow merge point.
  void pushCFGHistoryJoin(SILBasicBlock *predBlock);

  Node *pop();
  void print(ASTContext &ctx, llvm::raw_ostream &os) const;
  SWIFT_DEBUG_DUMPER(dump(ASTContext &ctx)) { print(ctx, llvm::dbgs()); }
};

class IsolationHistory::Node final
    : private llvm::TrailingObjects<IsolationHistory::Node, Element> {
  friend IsolationHistory;
  friend TrailingObjects;

public:
  enum Kind {
    /// Add a new element to its own region. The region will only consist of
    /// element.
    AddNewRegionForElement,

    /// Remove an element from a region which it is the only element of.
    RemoveLastElementFromRegion,

    /// Remove an element from a region which still has elements remaining.
    ///
    /// This is different from RemoveLastElementFromRegion since we store the
    /// other element.
    RemoveElementFromRegion,

    /// Given two elements, data and otherData, merge otherData into data's
    /// region.
    MergeElementRegions,

    /// At a CFG merge point, we merged two histories. We need to visit it
    /// recursively.
    CFGHistoryJoin,

    /// Signals that a sequence boundary has been found in the history and if we
    /// are processing a sequence, should stop processing.
    ///
    /// Clients may want to ensure that a set of history elements are pushed or
    /// popped together since the effects happen at the same time.
    /// HistorySequenceStart
    /// signifies that.
    SequenceBoundary,
  };

private:
  /// Tells what type of node that this is.
  Kind kind;

  /// The next pointer of the linked list.
  Node *next;

  /// The payload of a SequenceBoundary node: the location the "package" of
  /// history nodes this boundary ends is attributed to, plus the instruction
  /// the PartitionOp that produced the package came from.
  ///
  /// The location is tracked separately from the instruction because for
  /// PartitionOps sourced from a specific apply argument it is that argument's
  /// per-argument location rather than the instruction's own location.
  struct SequenceBoundaryInfo {
    SILLocation loc;
    SILInstruction *inst;
  };

  /// Contains:
  ///
  /// 1. A SILBasicBlock * if we have a CFGHistoryJoin — the predecessor block
  ///    whose exit partition was joined in. The joined branch's history head is
  ///    not stored; it is recovered on demand as the head of that block's exit
  ///    partition (from RegionAnalysis), which also gives the full partition to
  ///    keep rewinding across the join.
  /// 2. A SequenceBoundaryInfo if we have a SequenceBoundary.
  /// 3. An element otherwise.
  std::variant<Element, SILBasicBlock *, SequenceBoundaryInfo> data;

  /// Number of additional element arguments stored in the tail allocated array.
  unsigned numAdditionalElements;

  /// Access the tail allocated buffer of additional element arguments.
  MutableArrayRef<Element> getAdditionalElementArgs() {
    return getTrailingObjects(numAdditionalElements);
  }

  Node(Kind kind, Node *next) : kind(kind), next(next), data(nullptr) {}
  Node(Kind kind, Node *next, SILLocation loc, SILInstruction *inst)
      : kind(kind), next(next), data(SequenceBoundaryInfo{loc, inst}) {}
  Node(Kind kind, Node *next, Element value)
      : kind(kind), next(next), data(value), numAdditionalElements(0) {}
  Node(Kind kind, Node *next, Element primaryElement,
       std::initializer_list<Element> restOfTheElements)
      : kind(kind), next(next), data(primaryElement),
        numAdditionalElements(restOfTheElements.size()) {
    unsigned writeIndex = 0;
    for (Element restElt : restOfTheElements) {
      if (primaryElement == restElt) {
        continue;
      }

      getAdditionalElementArgs()[writeIndex] = restElt;
      ++writeIndex;
    }

    // Set writeIndex to n - 1.
    numAdditionalElements = writeIndex;
  }

  Node(Kind kind, Node *parent, Element lhsValue, ArrayRef<Element> rhsValue)
      : kind(kind), next(parent), data(lhsValue),
        numAdditionalElements(rhsValue.size()) {
    std::uninitialized_copy(rhsValue.begin(), rhsValue.end(),
                            getAdditionalElementArgs().data());
  }

  Node(Kind kind, Node *parent, Element lhsValue, Element rhsValue,
       ArrayRef<Element> otherRHSValues)
      : kind(kind), next(parent), data(lhsValue),
        numAdditionalElements(1 + otherRHSValues.size()) {
    getAdditionalElementArgs().data()[0] = rhsValue;
    std::uninitialized_copy(otherRHSValues.begin(), otherRHSValues.end(),
                            &getAdditionalElementArgs().data()[1]);
  }

  Node(Kind kind, Node *parent, SILBasicBlock *block)
      : kind(kind), next(parent), data(block), numAdditionalElements(0) {}

public:
  Kind getKind() const { return kind; }

  Node *getNext() const { return next; }
  void setNext(Node *newNext) { next = newNext; }

  Element getFirstArgAsElement() const {
    assert(kind != CFGHistoryJoin);
    assert(std::holds_alternative<Element>(data));
    return std::get<Element>(data);
  }

  /// The predecessor block whose exit partition this CFGHistoryJoin merged in.
  /// The joined branch's history is recovered as that block's exit-partition
  /// isolation history (see \c data).
  SILBasicBlock *getFirstArgAsBlock() const {
    assert(kind == CFGHistoryJoin);
    assert(std::holds_alternative<SILBasicBlock *>(data));
    return std::get<SILBasicBlock *>(data);
  }

  ArrayRef<Element> getAdditionalElementArgs() const {
    assert(kind == MergeElementRegions || kind == RemoveElementFromRegion);
    return const_cast<Node *>(this)->getAdditionalElementArgs();
  }

  bool isHistorySequenceBoundary() const {
    return getKind() == SequenceBoundary;
  }

  /// If this node is a CFG history join, return the predecessor block whose
  /// exit partition it merged in. Otherwise, return nullptr.
  SILBasicBlock *getHistorySequenceJoin() const {
    if (kind != CFGHistoryJoin)
      return nullptr;
    return getFirstArgAsBlock();
  }

  std::optional<SILLocation> getHistoryBoundaryLoc() const {
    if (kind != SequenceBoundary)
      return {};
    return std::get<SequenceBoundaryInfo>(data).loc;
  }

  /// If this node is a sequence boundary, the instruction whose PartitionOp
  /// produced the package of history nodes it ends. Null when the boundary was
  /// not pushed on behalf of a specific instruction (e.g. the initial partition
  /// built by \c Partition::singleRegion).
  SILInstruction *getHistoryBoundaryInst() const {
    if (kind != SequenceBoundary)
      return nullptr;
    return std::get<SequenceBoundaryInfo>(data).inst;
  }

  /// Returns true if rewinding this node changes the partition it is popped
  /// from. Sequence boundaries and CFG joins are pure markers: rewinding them
  /// leaves the element-to-region mapping alone.
  bool doesRewindingMutatePartition() const {
    switch (kind) {
    case AddNewRegionForElement:
    case RemoveLastElementFromRegion:
    case RemoveElementFromRegion:
    case MergeElementRegions:
      return true;
    case CFGHistoryJoin:
    case SequenceBoundary:
      return false;
    }
    llvm_unreachable("Covered switch isn't covered?!");
  }

  void print(ASTContext &ctx, llvm::raw_ostream &os,
             unsigned whitespacePrefix) const;
  void print(ASTContext &ctx, llvm::raw_ostream &os) const {
    print(ctx, os, 0);
  }
  SWIFT_DEBUG_DUMPER(dump(ASTContext &ctx)) { print(ctx, llvm::dbgs()); }

  /// Print this node on a single line without a trailing newline.
  void printOneLine(llvm::raw_ostream &os,
                    const SourceManager &sourceMgr) const;
};

class IsolationHistory::Factory {
  friend IsolationHistory;
  using Node = IsolationHistory::Node;

  llvm::BumpPtrAllocator &allocator;

  /// Whether the histories this hands out record anything. See the note on
  /// \c IsolationHistory for why this is opt-in.
  bool enabled;

public:
  /// \p enabled whether the histories this hands out record nodes. Pass
  /// \c swift::shouldEmitIsolationHistoryFor(fn) for the function being
  /// analyzed; pass true only when the client is going to rewind the history
  /// regardless, as the unit tests do.
  Factory(llvm::BumpPtrAllocator &allocator, bool enabled)
      : allocator(allocator), enabled(enabled) {}

  Factory(IsolationHistory::Factory &&other) = delete;
  Factory &operator=(IsolationHistory::Factory &&other) = delete;
  Factory(const IsolationHistory::Factory &other) = delete;
  Factory &operator=(const IsolationHistory::Factory &other) = delete;

  bool isEnabled() const { return enabled; }

  /// Returns a new isolation history without any history.
  IsolationHistory get() { return IsolationHistory(this); }
};

inline bool IsolationHistory::isEnabled() const {
  return factory && factory->enabled;
}

/// A struct that represents a specific "sending" operand of an ApplySite.
struct SendingOperandState {
  /// The dynamic isolation info of the region of value when we sent.
  ///
  /// This will contain the isolated value if we found one.
  std::optional<SILDynamicMergedIsolationInfo> isolationInfo;

  /// The dynamic isolation history at this point.
  IsolationHistory isolationHistory;

  /// Set to true if the element associated with the operand's value is closure
  /// captured by the user. In such a case, if our element is a sendable var of
  /// a non-Sendable type, we cannot access it since we could race against an
  /// assignment to the var in a closure.
  bool isClosureCaptured;

  /// Set to true if the operand was sent by a send with the
  /// SendDespiteMatchingIsolation flag. In such a case, a later use isn't
  /// squelched when the isolation of the function matches the isolation of the
  /// sending instruction.
  bool sentDespiteMatchingIsolation;

  SendingOperandState(IsolationHistory history)
      : isolationInfo(), isolationHistory(history), isClosureCaptured(false),
        sentDespiteMatchingIsolation(false) {}

  bool merge(SILDynamicMergedIsolationInfo newIsolationInfo) {
    if (!isolationInfo) {
      isolationInfo = newIsolationInfo;
      return true;
    }
    auto newIsolation = isolationInfo->merge(newIsolationInfo);
    if (!newIsolation)
      return false;
    isolationInfo = newIsolation;
    return true;
  }

  SILIsolationInfo getIsolationInfo() const {
    return isolationInfo.value().getIsolationInfo();
  }
};

class SendingOperandToStateMap {
  llvm::SmallDenseMap<Operand *, SendingOperandState> internalMap;
  IsolationHistory::Factory &isolationHistoryFactory;

public:
  SendingOperandToStateMap(IsolationHistory::Factory &isolationHistoryFactory)
      : isolationHistoryFactory(isolationHistoryFactory) {}
  SendingOperandState &get(Operand *op) const {
    auto *self = const_cast<SendingOperandToStateMap *>(this);
    auto history = IsolationHistory(&isolationHistoryFactory);
    return self->internalMap.try_emplace(op, SendingOperandState(history))
        .first->getSecond();
  }
};

} // namespace swift

namespace swift {

/// PartitionOpKind represents the different kinds of PartitionOps that
/// SILInstructions can be translated to
enum class PartitionOpKind : uint8_t {
  /// Assign one value to the region of another, takes two args, second arg
  /// must already be tracked with a non-sent region.
  ///
  /// In this case, we do not care if there is a value already in the SSA value,
  /// so this can be either an object value or an address value that is produced
  /// from an instruction. It cannot be an address produced by a different
  /// instruction that we are initializing or writing over.
  AssignDirect,

  /// Assign to a piece of memory produced by a different instruction
  /// indirectly. Takes 3 arguments:
  ///
  /// - arg1 (dest): the element representing the memory location being written.
  /// - arg2 (src): the element representing the value being stored.
  /// - arg3 (overwritten): the element for the value that was in the memory
  ///   before.
  ///
  /// NOTE: We do not care if there was actually a value in memory or not. We
  /// will track a new value for the overwritten value. If there wasn't anything
  /// in the memory location we will just have a disconnected value. We should
  /// track destruction more closely in the future.
  AssignIndirect,

  /// Assign one value to a fresh region, takes one arg.
  ///
  /// NOTE: This just produces a new value that is tracked by the dataflow. The
  /// isolation characteristics of the value are actually decided by
  /// tryToTrackValue and SILIsolationInfo::get().
  AssignFresh,

  /// Assign one value to a fresh region and then assign it to another value
  /// that was also just assign fresh. Takes two parameters. The first is the
  /// element to assign fresh and the second is the element to assign to.
  ///
  /// Used in combination with AssignFresh to initialize a chain of
  /// values. Different from Assign since Assign allows for errors to
  /// occur. This does not allow for any errors to be emitted since we are just
  /// initializing a chain of values.
  AssignFreshAssign,

  /// Merge the regions of two values, takes two args, both must be from
  /// non-sent regions.
  Merge,

  /// Send the region of a value if not already sent, takes one arg.
  Send,

  /// Due to an async let or something like that a value that was sent is
  /// no longer sent.
  UndoSend,

  /// Require the region of a value to be non-sent, takes one arg.
  Require,

  /// Emit an error saying that the given instruction was not understood for
  /// some reason and that a bug should be filed. It expects some sort of
  /// Element number since in most cases we need to define a value for later
  /// potential uses of the value (e.x.: an alloc_stack that we emit an unknown
  /// pattern error will have later uses that will use the value... without
  /// defining the value, the dataflow will assert).
  ///
  /// This is used if we need to reject the program and do not want to assert.
  UnknownPatternError,

  /// Require that a 'inout sending' parameter's region is not sent and
  /// disconnected at a specific function exiting term inst.
  ///
  /// This ensures that if users send away an inout sending parameter, the
  /// parameter is reinitialized with a disconnected value.
  ///
  /// Takes one parameter, the inout parameter that we need to check.
  InOutSendingAtFunctionExit,

  /// This is the result of an isolation crossing apply site. We need to emit a
  /// special error since we never allow this.
  ///
  /// DISCUSSION: This is actually just a form of "send". Sadly, we can not use
  /// "send" directly since "send" expects a SILOperand and these are values. So
  /// to work around the API issue, we have to use a different, specific entry.
  NonSendableIsolationCrossingResult,
};

/// PartitionOp represents a primitive operation that can be performed on
/// Partitions. This is part of the SendNonSendable SIL pass workflow:
/// first SILBasicBlocks are compiled to vectors of PartitionOps, then a fixed
/// point partition is found over the CFG.
class PartitionOp {
  using Element = PartitionPrimitives::Element;

public:
  enum class Flag : uint8_t {
    None,

    /// This is a require of a non-Sendable base that we have a Sendable use
    /// from. If the region was sent but at the sent point did not have any
    /// element of the region that was captured by reference in a closure, we
    /// can ignore the use.
    RequireOfMutableBaseOfSendableValue,

    /// This is a send that isn't elided when the sent region shares the
    /// isolation of the sending instruction, and whose later uses aren't
    /// squelched when the isolation of the function matches. Used for the
    /// captures that the body of an isolated noncopyable closure sends, which
    /// the body treats as disconnected.
    SendDespiteMatchingIsolation = 1 << 1,

    // RegionMergeReason is packed into bits 2-4 (3 bits total).
    // With 3 bits, we can represent 8 values (0-7).
    RegionMergeReasonBitStart = 2,
    RegionMergeReasonBitEnd = 5,

#ifdef REGION_MERGE_REASON_DEF
#error "REGION_MERGE_REASON_DEF already defined"
#endif
#define REGION_MERGE_REASON_DEF(NAME)                                          \
  RegionMergeReason##NAME = uint8_t(RegionMergeReason::NAME)                   \
                            << RegionMergeReasonBitStart
    REGION_MERGE_REASON_DEF(Assign),
    REGION_MERGE_REASON_DEF(ActorIntroducingInst),
    REGION_MERGE_REASON_DEF(NonisolatedClosure),
    REGION_MERGE_REASON_DEF(Builtin),
    REGION_MERGE_REASON_DEF(NonisolatedFunction),
#undef REGION_MERGE_REASON_DEF

    // Mask = ((1 << number_of_bits) - 1) << first_bit
    // With 3 bits starting at bit 2: ((1 << 3) - 1) << 2 = 7 << 2 = 0b11100
    RegionMergeReasonMask = uint8_t(unsigned(1 << (RegionMergeReasonBitEnd -
                                                   RegionMergeReasonBitStart)) -
                                    1)
                            << RegionMergeReasonBitStart,
    RegionMergeReasonFirst = RegionMergeReasonAssign,
    RegionMergeReasonLast = RegionMergeReasonNonisolatedFunction,
  };

  static_assert((uint8_t(Flag::RequireOfMutableBaseOfSendableValue) |
                 uint8_t(Flag::SendDespiteMatchingIsolation)) <
                    (1 << unsigned(Flag::RegionMergeReasonBitStart)) &&
                "Flags overlap the RegionMergeReason bits");
  static_assert((1 << unsigned(Flag::RegionMergeReasonBitStart)) <=
                    unsigned(Flag::RegionMergeReasonFirst) &&
                "Out of bit region");
  static_assert((1 << unsigned(Flag::RegionMergeReasonBitEnd)) >
                    uint8_t(Flag::RegionMergeReasonLast) &&
                "Out of bit region");
  using Options = OptionSet<Flag>;

private:
  /// Record the SILInstruction that this PartitionOp was generated from, if
  /// generated during compilation from a SILBasicBlock
  PointerUnion<SILInstruction *, Operand *> source;

  std::optional<Element> opArg1;
  std::optional<Element> opArg2;
  std::optional<Element> opArg3;

  PartitionOpKind opKind;

  uint8_t options;

  /// The features that applying this op adds to the region that it produces.
  ///
  /// Only used by merges which propagate forward any features from their components.
  RegionFeatures features;

  // TODO: can the following declarations be merged?
  PartitionOp(PartitionOpKind opKind, Element arg1,
              SILInstruction *sourceInst = nullptr, Options options = {})
      : source(sourceInst), opArg1(arg1), opKind(opKind),
        options(options.toRaw()) {
    assert(((opKind != PartitionOpKind::Send &&
             opKind != PartitionOpKind::UndoSend) ||
            sourceInst) &&
           "Send needs a sourceInst");
  }

  PartitionOp(PartitionOpKind opKind, Element arg1, Operand *sourceOperand,
              Options options = {})
      : source(sourceOperand), opArg1(arg1), opKind(opKind),
        options(options.toRaw()) {
    assert(((opKind != PartitionOpKind::Send &&
             opKind != PartitionOpKind::UndoSend) ||
            bool(sourceOperand)) &&
           "Send needs a sourceInst");
  }

  PartitionOp(PartitionOpKind opKind, Element arg1, Element arg2,
              SILInstruction *sourceInst = nullptr, Options options = {})
      : source(sourceInst), opArg1(arg1), opArg2(arg2), opKind(opKind),
        options(options.toRaw()) {
    assert(((opKind != PartitionOpKind::Send &&
             opKind != PartitionOpKind::UndoSend) ||
            sourceInst) &&
           "Send needs a sourceInst");
  }

  PartitionOp(PartitionOpKind opKind, Element arg1, Element arg2,
              Operand *sourceOp = nullptr, Options options = {},
              RegionMergeReason reason = RegionMergeReason::Unknown)
      : source(sourceOp), opArg1(arg1), opArg2(arg2), opKind(opKind),
        options(options) {
    // Use the helper to put the reason in so we do not hard code it here.
    setRegionMergeReason(reason);
    assert((opKind == PartitionOpKind::AssignDirect ||
            opKind == PartitionOpKind::Merge) &&
           "Only supported for assign_direct, merge, and merge_failure");
  }

  PartitionOp(PartitionOpKind opKind, Element arg1, Element arg2, Element arg3,
              Operand *sourceOp = nullptr, Options options = {})
      : source(sourceOp), opArg1(arg1), opArg2(arg2), opArg3(arg3),
        opKind(opKind), options(options) {
    assert(opKind == PartitionOpKind::AssignIndirect &&
           "Only supported for assign_indirect");
  }

  PartitionOp(PartitionOpKind opKind, SILInstruction *sourceInst,
              Options options = {})
      : source(sourceInst), opKind(opKind), options(options) {}

  friend class Partition;

public:
  static PartitionOp AssignDirect(Element destElt, Element srcElt,
                                  Operand *srcOperand = nullptr) {
    return PartitionOp(PartitionOpKind::AssignDirect, destElt, srcElt,
                       srcOperand);
  }

  static PartitionOp AssignIndirect(Element destElt, Element srcElt,
                                    Element overwrittenDestValueElt,
                                    Operand *srcOperand = nullptr) {
    return PartitionOp(PartitionOpKind::AssignIndirect, destElt, srcElt,
                       overwrittenDestValueElt, srcOperand);
  }

  static PartitionOp AssignFresh(Element elt,
                                 SILInstruction *sourceInst = nullptr) {
    return PartitionOp(PartitionOpKind::AssignFresh, elt, sourceInst);
  }

  /// Assign fresh \p elt and then assign it to \p srcElt.
  ///
  /// Used as part of emitting a sequence of AssignFresh that join the same
  /// element.
  static PartitionOp AssignFreshAssign(Element elt, Element srcElt,
                                       SILInstruction *sourceInst = nullptr) {
    return PartitionOp(PartitionOpKind::AssignFreshAssign, elt, srcElt,
                       sourceInst);
  }

  static PartitionOp Send(Element tgt, Operand *sendingOp,
                          Options options = {}) {
    return PartitionOp(PartitionOpKind::Send, tgt, sendingOp, options);
  }

  static PartitionOp UndoSend(Element tgt, SILInstruction *unsendingInst) {
    return PartitionOp(PartitionOpKind::UndoSend, tgt, unsendingInst);
  }

  /// Merge the regions of \p destElement and \p srcElement.
  ///
  /// If the two regions are distinct, the merged region gains \p features.
  static PartitionOp Merge(Element destElement, Element srcElement,
                           RegionMergeReason reason,
                           Operand *sourceOperand = nullptr,
                           RegionFeatures features = {}) {
    auto op = PartitionOp(PartitionOpKind::Merge, destElement, srcElement,
                          sourceOperand, {}, reason);
    op.features = features;
    return op;
  }

  static PartitionOp Require(Element tgt, SILInstruction *sourceInst = nullptr,
                             Options options = {}) {
    return PartitionOp(PartitionOpKind::Require, tgt, sourceInst, options);
  }

  static PartitionOp UnknownPatternError(Element elt,
                                         SILInstruction *sourceInst) {
    return PartitionOp(PartitionOpKind::UnknownPatternError, elt, sourceInst);
  }

  static PartitionOp InOutSendingAtFunctionExit(Element elt,
                                                SILInstruction *sourceInst) {
    return PartitionOp(PartitionOpKind::InOutSendingAtFunctionExit, elt,
                       sourceInst);
  }

  static PartitionOp
  NonSendableIsolationCrossingResult(Element elt, SILInstruction *sourceInst) {
    return PartitionOp(PartitionOpKind::NonSendableIsolationCrossingResult, elt,
                       sourceInst);
  }

  bool operator==(const PartitionOp &other) const {
    return opKind == other.opKind && opArg1 == other.opArg1 &&
           opArg2 == other.opArg2 && opArg3 == other.opArg3 &&
           source == other.source && options == other.options &&
           features.toRaw() == other.features.toRaw();
  };

  bool operator<(const PartitionOp &other) const {
    if (opKind != other.opKind)
      return opKind < other.opKind;

    if (opArg1 != other.opArg1) {
      // null < non-null always.
      if (!opArg1.has_value() && other.opArg1.has_value())
        return true;
      // non-null >= null always.
      if (opArg1.has_value() && !other.opArg1.has_value())
        return false;
      return *opArg1 < other.opArg1;
    }

    if (opArg2 != other.opArg2) {
      // null < non-null always.
      if (!opArg2.has_value() && other.opArg2.has_value())
        return true;
      // non-null >= null always.
      if (opArg2.has_value() && !other.opArg2.has_value())
        return false;
      return *opArg2 < other.opArg2;
    }

    if (opArg3 != other.opArg3) {
      // null < non-null always.
      if (!opArg3.has_value() && other.opArg3.has_value())
        return true;
      // non-null >= null always.
      if (opArg3.has_value() && !other.opArg3.has_value())
        return false;
      return *opArg3 < other.opArg3;
    }

    if (source != other.source) {
      return source < other.source;
    }

    if (options != other.options)
      return options < other.options;

    return features.toRaw() < other.features.toRaw();
  }

  PartitionOpKind getKind() const { return opKind; }

  RegionFeatures getRegionFeatures() const { return features; }

  Element getOpArg1() const { return opArg1.value(); }
  Element getOpArg2() const { return opArg2.value(); }
  Element getOpArg3() const { return opArg3.value(); }

  /// Return options without merge failure reasons. Those are just stored
  /// inline.
  Options getOptions() const {
    return Options(options & ~uint8_t(Flag::RegionMergeReasonMask));
  }

  RegionMergeReason getRegionMergeReason() const {
    // Apply the mask and then shift over the final result.
    return RegionMergeReason((options & uint8_t(Flag::RegionMergeReasonMask)) >>
                             uint8_t(Flag::RegionMergeReasonBitStart));
  }

  void setRegionMergeReason(RegionMergeReason reason) {
    // Mask out the old bits and shift in the new bits.
    options = (options & ~uint8_t(Flag::RegionMergeReasonMask)) |
              (uint8_t(reason) << unsigned(Flag::RegionMergeReasonBitStart));
  }

  void getOpArgs(SmallVectorImpl<Element> &args) const {
    if (opArg1.has_value())
      args.push_back(*opArg1);
    if (opArg2.has_value())
      args.push_back(*opArg2);
    if (opArg3.has_value())
      args.push_back(*opArg3);
  }

  SILInstruction *getSourceInst() const {
    if (isa<Operand *>(source))
      return cast<Operand *>(source)->getUser();
    return cast<SILInstruction *>(source);
  }

  bool hasSourceInst() const { return isa<SILInstruction *>(source); }

  Operand *getSourceOp() const { return cast<Operand *>(source); }

  SILLocation getSourceLoc() const { return getSourceInst()->getLoc(); }

  void print(llvm::raw_ostream &os, bool extraSpace = false) const;

  SWIFT_DEBUG_DUMP { print(llvm::dbgs()); }
};

/// A map from Element -> Region that represents the current partition set.
class Partition {
public:
  /// A class defined in PartitionUtils unittest used to grab state from
  /// Partition without exposing it to other users.
  struct PartitionTester;

  using Element = PartitionPrimitives::Element;
  using Region = PartitionPrimitives::Region;
  using SendingOperandSet = ImmutablePointerSet<Operand *>;
  using SendingOperandSetFactory = ImmutablePointerSetFactory<Operand *>;
  using IsolationHistoryNode = IsolationHistory::Node;

private:
  /// A map from a region number to a instruction that sends it.
  ///
  /// All we care is that we ever track a single SILInstruction for a region
  /// since we are fine with emitting a single error per value and letting the
  /// user recompile. If this is an ask for in the future, we can use a true
  /// multi map here. The implication of this is that when we are performing
  /// dataflow we use a union operation to combine CFG elements and just take
  /// the first instruction that we see.
  ///
  /// NOTE: This should never be touched directly without canonicalizing!
  llvm::SmallMapVector<Region, SendingOperandSet *, 2> regionToSendingOpMap;

  /// A map from a region number to the features of that region. Regions
  /// without any associated features are not present in the map.
  ///
  /// NOTE: This should never be touched directly without canonicalizing!
  llvm::SmallMapVector<Region, RegionFeatures, 2> regionToFeaturesMap;

  /// Label each index with a non-negative (unsigned) label if it is associated
  /// with a valid region.
  ///
  /// NOTE: This should never be touched directly without canonicalizing!
  std::map<Element, Region> elementToRegionMap;

  /// Track a label that is guaranteed to be strictly larger than all in use,
  /// and therefore safe for use as a fresh label.
  Region nextAvailableRegionNum = Region(0);

  /// An immutable data structure that we use to push/pop isolation history.
  IsolationHistory history;

  /// In a canonical partition, all regions are labelled with the smallest index
  /// of any member. Certain operations like join and equals rely on
  /// canonicality so when it's invalidated this boolean tracks that, and it
  /// must be reestablished by a call to canonicalize().
  bool canonical;

public:
  Partition(IsolationHistory history)
      : elementToRegionMap({}), history(history), canonical(true) {}

  /// 1-arg constructor used when canonicality will be immediately invalidated,
  /// so set to false to begin with
  Partition(IsolationHistory history, bool canonical)
      : elementToRegionMap({}), history(history), canonical(canonical) {}

  /// Return a new Partition that has a single region containing the elements of
  /// \p indices.
  static Partition singleRegion(SILLocation loc, ArrayRef<Element> indices,
                                IsolationHistory inputHistory);

  /// Test two partititons for equality by first putting them in canonical form
  /// then comparing for exact equality.
  ///
  /// Runs in linear time.
  static bool equals(const Partition &fst, const Partition &snd) {
    fst.canonicalize();
    snd.canonicalize();

    return fst.elementToRegionMap == snd.elementToRegionMap &&
           fst.regionToSendingOpMap.size() == snd.regionToSendingOpMap.size() &&
           llvm::all_of(
               fst.regionToSendingOpMap,
               [&snd](const std::pair<Region, SendingOperandSet *> &p) {
                 auto sndIter = snd.regionToSendingOpMap.find(p.first);
                 return sndIter != snd.regionToSendingOpMap.end() &&
                        sndIter->second == p.second;
               }) &&
           fst.regionToFeaturesMap.size() == snd.regionToFeaturesMap.size() &&
           llvm::all_of(fst.regionToFeaturesMap,
                        [&snd](const std::pair<Region, RegionFeatures> &p) {
                          auto sndIter = snd.regionToFeaturesMap.find(p.first);
                          return sndIter != snd.regionToFeaturesMap.end() &&
                                 sndIter->second.toRaw() == p.second.toRaw();
                        });
  }

  bool isTrackingElement(Element val) const {
    // This is safe to perform without canonicalizing.
    return elementToRegionMap.count(val);
  }

  /// Mark val as having been sent.
  void markSent(Element val, SendingOperandSet *sendingOperandSet);

  /// If val was marked as sent, unmark it as sent. Returns true if we found
  /// that \p val was sent. We return false otherwise.
  bool undoSend(Element val);

  /// If \p newElt is not being tracked, create a new region for \p newElt. If
  /// \p newElt is already being tracked, remove it from its old region as well.
  ///
  /// \arg updateHistory internal parameter used to determine if we should
  /// update the history. External users shouldn't use this
  void trackNewElement(Element newElt, bool updateHistory = true);

  /// Assigns \p oldElt to the region associated with \p newElt.
  void assignElement(Element oldElt, Element newElt, bool updateHistory = true);

  bool areElementsInSameRegion(Element firstElt, Element secondElt) const {
    canonicalize();
    return elementToRegionMap.at(firstElt) == elementToRegionMap.at(secondElt);
  }

  Region getRegion(Element elt) const {
    canonicalize();
    return elementToRegionMap.at(elt);
  }

  /// Return the features of the region of \p elt.
  RegionFeatures getRegionFeatures(Element elt) const {
    return getRegionFeatures(getRegion(elt));
  }

  /// Return the features of \p region.
  RegionFeatures getRegionFeatures(Region region) const {
    canonicalize();
    auto iter = regionToFeaturesMap.find(region);
    if (iter == regionToFeaturesMap.end())
      return {};
    return iter->second;
  }

  /// Add \p features to the features of the region of \p elt.
  void addRegionFeatures(Element elt, RegionFeatures features);

  using iterator = std::map<Element, Region>::iterator;
  using const_iterator = std::map<Element, Region>::const_iterator;

private:
  iterator begin() { return elementToRegionMap.begin(); }
  iterator end() { return elementToRegionMap.end(); }
  const_iterator begin() const { return elementToRegionMap.begin(); }
  const_iterator end() const { return elementToRegionMap.end(); }

public:
  /// Return an iterator over the element/range in this partition. Will
  /// canonicalize the region if necessary to ensure that elements are matched
  /// to their canonical region.
  ///
  /// NOTE: To work with iterators without canonicalizing, please use begin/end
  /// directly. This should only be done internally to the Partition
  /// implementation. We never want to expose
  llvm::iterator_range<const_iterator> range() const {
    canonicalize();
    return {begin(), end()};
  }

  void clearSendingOperandState() { regionToSendingOpMap.clear(); }

  Partition removingSendingOperandState() const {
    Partition p = *this;
    p.clearSendingOperandState();
    return p;
  }

  /// Pop and undo one history node from this partition, returning the node that
  /// was popped (its effect on the partition has already been reversed), or
  /// null when the history is empty. Multiple nodes can make up one PartitionOp
  /// worth of history; a caller rewinds by calling this in a loop and
  /// inspecting each returned node (e.g. its kind, flow value, or — for a
  /// CFGHistoryJoin — its predecessor block).
  ///
  /// A popped CFGHistoryJoin appends its predecessor block to
  /// \p foundJoinedBlocks; the joined branch itself is recovered from that
  /// block's exit partition.
  ///
  /// This can only be used if one is not tracking sending-operand state (see
  /// \c clearSendingOperandState / \c removingSendingOperandState) — history
  /// rewinding does not use send information.
  const IsolationHistoryNode *
  popHistoryOnce(SmallVectorImpl<SILBasicBlock *> &foundJoinedBlocks);

  /// Returns true if this value has any isolation history stored.
  bool hasHistory() const { return bool(history.getHead()); }

  /// True when this partition's history is being recorded, and so when it is
  /// worth snapshotting the partition for a later isolation-history walk.
  ///
  /// Distinct from \c hasHistory(): a partition can be recording and not have
  /// pushed anything yet.
  bool isRecordingIsolationHistory() const { return history.isEnabled(); }

  /// Returns the number of nodes of stored history.
  ///
  /// NOTE: Do not use this in real code... only intended to be used in testing
  /// code.
  unsigned historySize() const {
    unsigned count = 0;
    auto *head = history.getHead();
    if (!head)
      return count;
    ++count;

    while ((head = head->getNext()))
      ++count;

    return count;
  }

  /// Return a copy of our isolation history.
  IsolationHistory getIsolationHistory() const { return history; }

  /// Construct the partition corresponding to the union of the two passed
  /// partitions.
  ///
  /// NOTE: snd is passed in as mutable since we may canonicalize snd. We will
  /// not perform any further mutations to snd.
  ///
  /// \p sndBlock is the predecessor block \p snd is the exit partition of, if
  /// known; it is recorded on the CFG history join so the join can later be
  /// rewound by recovering \p sndBlock's exit partition.
  ///
  /// Runs in quadratic time.
  static Partition join(const Partition &fst, Partition &snd,
                        SILBasicBlock *sndBlock = nullptr);

  void dump_labels() const LLVM_ATTRIBUTE_USED {
    llvm::dbgs() << "Partition";
    if (canonical)
      llvm::dbgs() << "(canonical)";
    llvm::dbgs() << "(fresh=" << nextAvailableRegionNum << "){";
    for (const auto &[i, label] : elementToRegionMap)
      llvm::dbgs() << "[" << i << ": " << label << "] ";
    llvm::dbgs() << "}\n";
  }

  SWIFT_DEBUG_DUMP { print(llvm::dbgs()); }

  /// Print out this partition.
  ///
  /// If passed in printRegionIsolation is expected to print to the passed in
  /// stream a representation of the region and return true if it actually
  /// printed anything. If it returns true, we will emit a ' :' afterwards. If
  /// false, we will not emit anything. The suggestion would be to just print
  /// for non-disconnected isolations.
  void print(llvm::raw_ostream &os,
             std::function<bool(llvm::raw_ostream &, Region)>
                 printRegionIsolation = nullptr) const;

  SWIFT_DEBUG_DUMPER(dumpVerbose()) { printVerbose(llvm::dbgs()); }

  void printVerbose(llvm::raw_ostream &os) const;

  SWIFT_DEBUG_DUMPER(dumpHistory()) { printHistory(llvm::dbgs()); }
  void printHistory(llvm::raw_ostream &os) const;

  /// See docs on \p history.pushHistorySequenceBoundary().
  IsolationHistoryNode *
  pushHistorySequenceBoundary(SILLocation loc, SILInstruction *inst = nullptr) {
    return history.pushHistorySequenceBoundary(loc, inst);
  }

private:
  /// The non-const body behind \c canonicalize.
  void canonicalizeImpl();

  /// Return region if we have it. Will canonicalize the partition b
  std::optional<Region> maybeGetRegion(Element elt) const {
    canonicalize();
    auto iter = elementToRegionMap.find(elt);
    if (iter == elementToRegionMap.end())
      return {};
    return iter->second;
  }

public:
  bool isSent(Element val) {
    if (auto r = maybeGetRegion(val))
      return regionToSendingOpMap.count(*r);
    return false;
  }

  /// Return the instruction that sent \p val's region or nullptr
  /// otherwise.
  SendingOperandSet *getSentOperandSet(Element val) {
    auto region = maybeGetRegion(val);
    if (!region)
      return nullptr;
    auto iter2 = regionToSendingOpMap.find(*region);
    if (iter2 == regionToSendingOpMap.end())
      return nullptr;
    auto *set = iter2->second;
    assert(!set->empty());
    return set;
  }

  /// Validate that all regions in the regionToSentOpMap and the
  /// regionToFeaturesMap exist in the elementToRegionMap.
  ///
  /// Asserts when NDEBUG is set. Does nothing otherwise.
  void validateRegionToSendingOpMapRegions() {
#ifndef NDEBUG
    canonicalize();
    llvm::SmallSet<Region, 8> regions;
    for (auto [eltNo, regionNo] : elementToRegionMap) {
      regions.insert(regionNo);
    }
    for (auto [regionNo, opSet] : regionToSendingOpMap) {
      assert(regions.contains(regionNo) && "Region doesn't exist?!");
    }
    for (auto [regionNo, features] : regionToFeaturesMap) {
      assert(regions.contains(regionNo) && "Region doesn't exist?!");
    }
#endif
  }

  /// Used only in assertions, check that Partitions promised to be canonical
  /// are actually canonical
  bool is_canonical_correct();

  /// Merge the regions of two indices while maintaining canonicality. Returns
  /// the final region used.
  ///
  /// This runs in linear time.
  Region merge(Element fst, Element snd, bool updateHistory = true);

private:
  /// A canonical region is defined to have its region number as equal to the
  /// minimum element number of all of its assigned element numbers. This
  /// routine goes through the element -> region map and transforms the
  /// partition state to restore this property.
  ///
  /// This runs in linear time.
  ///
  /// Const because canonicalization only relabels regions: it never changes
  /// which elements share a region, so it does not change what this partition
  /// means. Being callable on a const partition lets a read-only query run
  /// against a partition the caller does not own, instead of copying it first
  /// just to be allowed to ask.
  void canonicalize() const;

  /// Walk the elementToRegionMap updating all elements in the region of \p
  /// targetElement will be changed to now point at \p newRegion.
  ///
  /// \arg mergedElements out parameter that includes all elements in the old
  /// region that were updated. It does not include elementInOldRegion.
  void horizontalUpdate(Element elementInOldRegion, Region newRegion,
                        SmallVectorImpl<Element> &mergedElements);

  /// Push onto the history list that \p element should be added into its own
  /// independent region.
  IsolationHistoryNode *pushNewElementRegion(Element element) {
    return history.pushNewElementRegion(element);
  }

  /// Push onto the history that \p element should be removed from the region it
  /// belongs to and that \p element is the last element in that region.
  void pushRemoveLastElementFromRegion(Element element) {
    history.pushRemoveLastElementFromRegion(element);
  }

  /// Push onto the history that \p elementToRemove should be removed from the
  /// region which \p elementFromOldRegion belongs to.
  void pushRemoveElementFromRegion(Element elementFromOldRegion,
                                   Element elementToRemove) {
    history.pushRemoveElementFromRegion(elementFromOldRegion, elementToRemove);
  }

  /// Record that \p predBlock's exit partition was merged into this partition's
  /// history at a control-flow merge point.
  void pushCFGHistoryJoin(SILBasicBlock *predBlock) {
    history.pushCFGHistoryJoin(predBlock);
  }

  /// \see IsolationHistory::pushMergeElementRegions.
  void
  pushMergeElementRegions(Element elementInNewRegion,
                          Element elementInOldRegion,
                          ArrayRef<Element> otherElementsInOldRegion = {}) {
    history.pushMergeElementRegions(elementInNewRegion, elementInOldRegion,
                                    otherElementsInOldRegion);
  }

  /// Remove a single element without touching the region to sending inst
  /// multimap. Assumes that the element is never the last element in a region.
  ///
  /// Just a helper routine.
  void removeElement(Element e) {
    // We added an element to its own region... so we should remove it and it
    // should be the last element in the region.
    bool result = elementToRegionMap.erase(e);
    canonical = false;
    assert(result && "Failed to erase?!");
  }
};

} // namespace swift

namespace llvm {

inline llvm::raw_ostream &operator<<(llvm::raw_ostream &os,
                                     const swift::Partition &p) {
  p.print(os);
  return os;
}

} // namespace llvm

namespace swift {

/// Swift style enum we use to decouple and reduce boilerplate in between the
/// diagnostic and non-diagnostic part of the infrastructure.
///
/// NOTE: This is a noncopyable type so that we can store Partitions in these
/// errors without copying them all over the place.
class PartitionOpError {
public:
  using Element = PartitionPrimitives::Element;
  using Region = PartitionPrimitives::Region;

  enum Kind {
#define PARTITION_OP_ERROR(NAME) NAME,
#include "PartitionOpError.def"
  };

  struct UnknownCodePatternError {
    const PartitionOp *op;

    UnknownCodePatternError(const PartitionOp &op) : op(&op) {}
    UnknownCodePatternError(UnknownCodePatternError &&other) = default;
    UnknownCodePatternError &
    operator=(UnknownCodePatternError &&other) = default;

    void print(llvm::raw_ostream &os, RegionAnalysisValueMap &valueMap) const;

    SWIFT_DEBUG_DUMPER(dump(RegionAnalysisValueMap &valueMap)) {
      print(llvm::dbgs(), valueMap);
    }
  };

  struct LocalUseAfterSendError {
    const PartitionOp *op;
    Element sentElement;
    Operand *sendingOp;

    /// The features of the region that the error is about.
    RegionFeatures regionFeatures;

    LocalUseAfterSendError(const PartitionOp &op, Element elt,
                           Operand *sendingOp)
        : op(&op), sentElement(elt), sendingOp(sendingOp) {}

    LocalUseAfterSendError(LocalUseAfterSendError &&other) = default;
    LocalUseAfterSendError &operator=(LocalUseAfterSendError &&other) = default;

    void print(llvm::raw_ostream &os, RegionAnalysisValueMap &valueMap) const;

    SWIFT_DEBUG_DUMPER(dump(RegionAnalysisValueMap &valueMap)) {
      print(llvm::dbgs(), valueMap);
    }
  };

  struct SentNeverSendableError {
    const PartitionOp *op;
    Element sentElement;
    SILDynamicMergedIsolationInfo isolationRegionInfo;

    /// The partition at the point where the error was emitted, for isolation
    /// history rewinding. None when history recording is off for this function.
    std::optional<Partition> partition;

    /// The features of the region that the error is about.
    RegionFeatures regionFeatures;

    SentNeverSendableError(const PartitionOp &op, Element sentElement,
                           SILDynamicMergedIsolationInfo isolationRegionInfo,
                           std::optional<Partition> &&p)
        : op(&op), sentElement(sentElement),
          isolationRegionInfo(isolationRegionInfo), partition(std::move(p)) {}

    SentNeverSendableError(SentNeverSendableError &&other) = default;
    SentNeverSendableError &operator=(SentNeverSendableError &&other) = default;

    void print(llvm::raw_ostream &os, RegionAnalysisValueMap &valueMap) const;

    SWIFT_DEBUG_DUMPER(dump(RegionAnalysisValueMap &valueMap)) {
      print(llvm::dbgs(), valueMap);
    }
  };

  struct AssignNeverSendableIntoSendingResultError {
    const PartitionOp *op;
    Element destElement;
    SILFunctionArgument *destValue;
    Element srcElement;
    SILValue srcValue;
    SILDynamicMergedIsolationInfo srcIsolationRegionInfo;

    /// The partition at the assignment, for isolation history rewinding. None
    /// when history recording is off for this function.
    std::optional<Partition> partition;

    /// The features of the region that the error is about.
    RegionFeatures regionFeatures;

    AssignNeverSendableIntoSendingResultError(
        const PartitionOp &op, Element destElement,
        SILFunctionArgument *destValue, Element srcElement, SILValue srcValue,
        SILDynamicMergedIsolationInfo srcIsolationRegionInfo,
        std::optional<Partition> &&p)
        : op(&op), destElement(destElement), destValue(destValue),
          srcElement(srcElement), srcValue(srcValue),
          srcIsolationRegionInfo(srcIsolationRegionInfo),
          partition(std::move(p)) {}

    AssignNeverSendableIntoSendingResultError(
        AssignNeverSendableIntoSendingResultError &&other) = default;
    AssignNeverSendableIntoSendingResultError &
    operator=(AssignNeverSendableIntoSendingResultError &&other) = default;

    void print(llvm::raw_ostream &os, RegionAnalysisValueMap &valueMap) const;

    SWIFT_DEBUG_DUMPER(dump(RegionAnalysisValueMap &valueMap)) {
      print(llvm::dbgs(), valueMap);
    }
  };

  struct InOutSendingNotInitializedAtExitError {
    const PartitionOp *op;
    Element sentElement;
    Operand *sendingOp;

    /// The features of the region that the error is about.
    RegionFeatures regionFeatures;

    InOutSendingNotInitializedAtExitError(const PartitionOp &op, Element elt,
                                          Operand *sendingOp)
        : op(&op), sentElement(elt), sendingOp(sendingOp) {}

    InOutSendingNotInitializedAtExitError(
        InOutSendingNotInitializedAtExitError &&other) = default;
    InOutSendingNotInitializedAtExitError &
    operator=(InOutSendingNotInitializedAtExitError &&other) = default;

    void print(llvm::raw_ostream &os, RegionAnalysisValueMap &valueMap) const;

    SWIFT_DEBUG_DUMPER(dump(RegionAnalysisValueMap &valueMap)) {
      print(llvm::dbgs(), valueMap);
    }
  };

  struct InOutSendingNotDisconnectedAtExitError {
    const PartitionOp *op;
    Element inoutSendingElement;
    SILDynamicMergedIsolationInfo isolationInfo;

    /// The partition at the exiting terminator, for isolation history
    /// rewinding. None when history recording is off for this function.
    std::optional<Partition> partition;

    /// The features of the region that the error is about.
    RegionFeatures regionFeatures;

    InOutSendingNotDisconnectedAtExitError(
        const PartitionOp &op, Element elt,
        SILDynamicMergedIsolationInfo isolation, std::optional<Partition> &&p)
        : op(&op), inoutSendingElement(elt), isolationInfo(isolation),
          partition(std::move(p)) {}

    InOutSendingNotDisconnectedAtExitError(
        InOutSendingNotDisconnectedAtExitError &&other) = default;
    InOutSendingNotDisconnectedAtExitError &
    operator=(InOutSendingNotDisconnectedAtExitError &&other) = default;

    void print(llvm::raw_ostream &os, RegionAnalysisValueMap &valueMap) const;

    SWIFT_DEBUG_DUMPER(dump(RegionAnalysisValueMap &valueMap)) {
      print(llvm::dbgs(), valueMap);
    }
  };

  struct InOutSendingReturnedError {
    const PartitionOp *op;

    /// The 'inout sending' parameter that caused the error to be emitted.
    Element inoutSendingElement;

    /// The actual returned value. If we return the 'inout sending' parameter
    /// then this will equal inoutSendingElement.
    Element returnedValue;

    /// If we are actor isolated due to being in the same region as the out
    /// parameter of a actor isolated method... this is that actor isolation.
    SILDynamicMergedIsolationInfo isolationInfo;

    /// If set, the emitter should downgrade this error to a warning.
    bool downgradeToWarning = false;

    /// The partition at the exiting terminator, for isolation history
    /// rewinding. None when history recording is off for this function.
    std::optional<Partition> partition;

    /// The features of the region that the error is about.
    RegionFeatures regionFeatures;

    InOutSendingReturnedError(const PartitionOp &op,
                              Element inoutSendingElement,
                              Element returnedValue,
                              SILDynamicMergedIsolationInfo isolationInfo = {},
                              std::optional<Partition> &&p = {})
        : op(&op), inoutSendingElement(inoutSendingElement),
          returnedValue(returnedValue), isolationInfo(isolationInfo),
          partition(std::move(p)) {}

    InOutSendingReturnedError(const PartitionOp &op,
                              Element inoutSendingElement,
                              SILDynamicMergedIsolationInfo isolationInfo = {},
                              std::optional<Partition> &&p = {})
        : InOutSendingReturnedError(op, inoutSendingElement,
                                    inoutSendingElement, isolationInfo,
                                    std::move(p)) {}

    InOutSendingReturnedError(InOutSendingReturnedError &&other) = default;
    InOutSendingReturnedError &
    operator=(InOutSendingReturnedError &&other) = default;

    void print(llvm::raw_ostream &os, RegionAnalysisValueMap &valueMap) const;

    SWIFT_DEBUG_DUMPER(dump(RegionAnalysisValueMap &valueMap)) {
      print(llvm::dbgs(), valueMap);
    }
  };

  struct InOutSendingParametersInSameRegionError {
    const PartitionOp *op;
    Element firstInoutSendingParam;
    SmallVector<Element, 1> otherInOutSendingParams;

    /// The partition at the exiting terminator, for isolation history
    /// rewinding. None when history recording is off for this function.
    std::optional<Partition> partition;

    /// The features of the region that the error is about.
    RegionFeatures regionFeatures;

    InOutSendingParametersInSameRegionError(
        const PartitionOp &op, Element firstInoutSendingParam,
        SmallVector<Element, 1> &&otherInOutSendingParams,
        std::optional<Partition> &&p)
        : op(&op), firstInoutSendingParam(firstInoutSendingParam),
          otherInOutSendingParams(std::move(otherInOutSendingParams)),
          partition(std::move(p)) {}

    InOutSendingParametersInSameRegionError(
        InOutSendingParametersInSameRegionError &&other) = default;
    InOutSendingParametersInSameRegionError &
    operator=(InOutSendingParametersInSameRegionError &&other) = default;

    void print(llvm::raw_ostream &os, RegionAnalysisValueMap &valueMap) const;

    SWIFT_DEBUG_DUMPER(dump(RegionAnalysisValueMap &valueMap)) {
      print(llvm::dbgs(), valueMap);
    }
  };

  struct NonSendableIsolationCrossingResultError {
    const PartitionOp *op;

    Element returnValueElement;

    NonSendableIsolationCrossingResultError(const PartitionOp &op,
                                            Element returnValue)
        : op(&op), returnValueElement(returnValue) {}

    NonSendableIsolationCrossingResultError(
        NonSendableIsolationCrossingResultError &&other) = default;
    NonSendableIsolationCrossingResultError &
    operator=(NonSendableIsolationCrossingResultError &&other) = default;

    void print(llvm::raw_ostream &os, RegionAnalysisValueMap &valueMap) const;

    SWIFT_DEBUG_DUMPER(dump(RegionAnalysisValueMap &valueMap)) {
      print(llvm::dbgs(), valueMap);
    }
  };

  /// Error emitted when attempting to merge two regions with incompatible
  /// isolation domains.
  ///
  /// This error is detected during partition evaluation when we try to merge
  /// a source region into a destination region, but their isolation attributes
  /// are incompatible (e.g., merging a task-isolated value into a MainActor-
  /// isolated value).
  ///
  /// The error contains:
  /// - srcRegionElt: An element from the source region being merged
  /// - dstRegionElt: An element from the destination region (merge target)
  /// - Isolation info for both regions
  /// - Reason: Context about why the merge is happening (assign, function call,
  ///   etc.), which enables emitting better diagnostics than just "a merge
  ///   happened here". For example, we can say "cannot pass X to function Y"
  ///   instead of "cannot merge region X into region Y".
  struct IncompatibleRegionMergeError {
    using Reason = RegionMergeReason;

    const PartitionOp *op;

    Element srcRegionElt;
    SILDynamicMergedIsolationInfo srcIsolationRegionInfo;
    Element dstRegionElt;
    SILDynamicMergedIsolationInfo dstIsolationRegionInfo;
    Reason reason;

    /// The partition *before* the failed merge, for isolation history
    /// rewinding. The two regions are still separate here -- the error is
    /// raised before assignElement/merge runs -- which is what lets each side
    /// be explained by its own independent walk. None when history recording is
    /// off.
    std::optional<Partition> partition;

    IncompatibleRegionMergeError(
        const PartitionOp &op, Element srcRegionElt,
        SILDynamicMergedIsolationInfo srcIsolationRegionInfo,
        Element dstRegionElt,
        SILDynamicMergedIsolationInfo dstIsolationRegionInfo,
        Reason reason = Reason::Unknown, std::optional<Partition> &&p = {})
        : op(&op), srcRegionElt(srcRegionElt),
          srcIsolationRegionInfo(srcIsolationRegionInfo),
          dstRegionElt(dstRegionElt),
          dstIsolationRegionInfo(dstIsolationRegionInfo), reason(reason),
          partition(std::move(p)) {}

    IncompatibleRegionMergeError(IncompatibleRegionMergeError &&other) =
        default;
    IncompatibleRegionMergeError &
    operator=(IncompatibleRegionMergeError &&other) = default;

    void print(llvm::raw_ostream &os, RegionAnalysisValueMap &valueMap) const;

    SWIFT_DEBUG_DUMPER(dump(RegionAnalysisValueMap &valueMap)) {
      print(llvm::dbgs(), valueMap);
    }
  };

#define PARTITION_OP_ERROR(NAME)                                               \
  static_assert(!std::is_copy_constructible_v<NAME##Error>,                    \
                #NAME " must not be copy constructable");                      \
  static_assert(std::is_move_constructible_v<NAME##Error>,                     \
                #NAME " must be move constructable");                          \
  static_assert(!std::is_copy_assignable_v<NAME##Error>,                       \
                #NAME " must not be copy assignable");                         \
  static_assert(std::is_move_assignable_v<NAME##Error>,                        \
                #NAME " must be move assignable");
#include "PartitionOpError.def"

private:
  Kind kind;
  std::variant<
#define PARTITION_OP_ERROR(NAME) NAME##Error,
#include "PartitionOpError.def"
      bool // sentinel value to avoid syntax issues.
      >
      data;

public:
#define PARTITION_OP_ERROR(NAME)                                               \
  PartitionOpError(NAME##Error &&error)                                        \
      : kind(Kind::NAME), data(std::move(error)) {}
#include "PartitionOpError.def"

  PartitionOpError(PartitionOpError &&error)
      : kind(error.kind), data(std::move(error.data)) {
    switch (getKind()) {
#define PARTITION_OP_ERROR(NAME)                                               \
  case NAME:                                                                   \
    assert(std::holds_alternative<NAME##Error>(data) &&                        \
           "Data has value that does not match kind?!");                       \
    break;
#include "PartitionOpError.def"
    }
  }

  PartitionOpError &operator=(PartitionOpError &&error) {
    kind = error.kind;
    data = std::move(error.data);

    switch (getKind()) {
#define PARTITION_OP_ERROR(NAME)                                               \
  case NAME:                                                                   \
    assert(std::holds_alternative<NAME##Error>(data) &&                        \
           "Data has value that does not match kind?!");                       \
    break;
#include "PartitionOpError.def"
    }
    return *this;
  }

  Kind getKind() const { return kind; }

  void print(llvm::raw_ostream &os, RegionAnalysisValueMap &valueMap) const {
    switch (getKind()) {
#define PARTITION_OP_ERROR(NAME)                                               \
  case NAME:                                                                   \
    return std::get<NAME##Error>(data).print(os, valueMap);
#include "PartitionOpError.def"
    }
    llvm_unreachable("Covered switch isn't covered?!");
  }

  SWIFT_DEBUG_DUMPER(dump(RegionAnalysisValueMap &valueMap)) {
    return print(llvm::dbgs(), valueMap);
  }

#define PARTITION_OP_ERROR(NAME)                                               \
  NAME##Error get##NAME##Error() && {                                          \
    assert(getKind() == Kind::NAME);                                           \
    return std::get<NAME##Error>(std::move(data));                             \
  }
#include "PartitionOpError.def"
};

/// A data structure that applies a series of PartitionOps to a single Partition
/// that it modifies.
///
/// Callers use CRTP to modify its behavior. Please see the definition below of
/// a "blank" subclass PartitionOpEvaluatorBaseImpl for a description of the
/// methods needing to be implemented by other CRTP subclasses.
template <typename Impl>
struct PartitionOpEvaluator {
private:
  Impl &asImpl() { return *reinterpret_cast<Impl *>(this); }
  const Impl &asImpl() const { return *reinterpret_cast<const Impl *>(this); }

public:
  using Element = PartitionPrimitives::Element;
  using Region = PartitionPrimitives::Region;
  using SendingOperandSetFactory = Partition::SendingOperandSetFactory;

#define PARTITION_OP_ERROR(NAME)                                               \
  using NAME##Error = PartitionOpError::NAME##Error;
#include "PartitionOpError.def"

protected:
  SendingOperandSetFactory &ptrSetFactory;
  SendingOperandToStateMap &operandToStateMap;

  Partition &p;

public:
  PartitionOpEvaluator(Partition &p, SendingOperandSetFactory &ptrSetFactory,
                       SendingOperandToStateMap &operandToStateMap)
      : ptrSetFactory(ptrSetFactory), operandToStateMap(operandToStateMap),
        p(p) {}

  /// Call shouldEmitVerboseLogging on our CRTP subclass.
  bool shouldEmitVerboseLogging() const {
    return asImpl().shouldEmitVerboseLogging();
  }

  void handleError(PartitionOpError &&error) {
    asImpl().handleError(std::move(error));
  }

  /// Call isActorDerived on our CRTP subclass.
  bool isActorDerived(Element elt) const {
    return asImpl().isActorDerived(elt);
  }

  SILIsolationInfo getIsolationRegionInfo(Element elt) const {
    return asImpl().getIsolationRegionInfo(elt);
  }

  /// Compute the isolation region info for all elements in \p region.
  ///
  /// The bool result is if it is captured by a closure element. That only is
  /// computed if \p sourceOp is non-null.
  std::optional<std::pair<SILDynamicMergedIsolationInfo, bool>>
  getIsolationRegionInfo(Region region, Operand *sourceOp) {
    bool isClosureCapturedElt = false;
    std::optional<SILDynamicMergedIsolationInfo> isolationRegionInfo;

    for (const auto &pair : p.range()) {
      if (pair.second == region) {
        auto other = getIsolationRegionInfo(pair.first);
        // If other is invalid, just return nil.
        if (!bool(other))
          return {};

        // Otherwise, if we haven't tracked any isolation region info
        // yet... just assign our optional to that and continue.
        if (!isolationRegionInfo.has_value()) {
          isolationRegionInfo = other;
          continue;
        }

        // If we have an isolation region info that is not invalid at this point
        // in our accumulator and other should not be invalid either. Perform
        // the merge.
        assert(isolationRegionInfo.has_value() && bool(*isolationRegionInfo) &&
               "Should have a valid, non-invalid isolation");
        isolationRegionInfo = isolationRegionInfo->merge(other);

        // Then check if as a result of merging, we now have an invalid value,
        // return nil in such a case.
        if (!bool(isolationRegionInfo.value()))
          return {};

        // Otherwise, gather if we have a closure capture.
        if (sourceOp) {
          isClosureCapturedElt |= isClosureCaptured(pair.first, sourceOp);
        }
      }
    }

    // If we found any element in our region, we should have a value in our
    // accumulator. This signals some sort of error. Return nil in such a case.
    if (!isolationRegionInfo.has_value())
      return {};

    // Otherwise, return the value that we computed.
    return {{isolationRegionInfo.value(), isClosureCapturedElt}};
  }

  /// Overload of \p getIsolationRegionInfo without an Operand.
  SILDynamicMergedIsolationInfo getIsolationRegionInfo(Region region) {
    if (auto opt = getIsolationRegionInfo(region, nullptr))
      return opt->first;
    return SILDynamicMergedIsolationInfo();
  }

  /// If \p region is not disconnected only because of an out parameter, return
  /// that out parameter. We do not care about other non-disconnected parameters
  /// since we always want to prefer the return error.
  SILValue findNonDisconnectedOutParameterInRegion(Region region) const {
    for (const auto &pair : p.range()) {
      if (pair.second != region)
        continue;
      auto info = getIsolationRegionInfo(pair.first);

      // If we do not have any isolation info, then something bad
      // happened. Return SILValue().
      if (!info)
        return {};

      // If we have something that is disconnected... continue. We do not care
      // about this.
      if (info.isDisconnected())
        continue;

      // See if we ahve an indirect out parameter...
      if (auto value = asImpl().getIndirectOutParameter(pair.first)) {
        return value;
      }

      // If this was not an out parameter, return {}.
      return {};
    }

    // After going over our loop, if result is not SILValue(), then we found
    // that our region is not disconnected due only to a single 'indirect out'
    // parameter. If SILValue() then we had all disconnected values. If we found
    // multiple non-disconnected things, we would have bailed earlier in the
    // loop itself.
    return SILValue();
  }

  /// If \p region is contains a sending indirect out parameter, return that.
  std::optional<Element> findSendingOutParameterInRegion(Region region) const {
    for (const auto &pair : p.range()) {
      if (pair.second != region)
        continue;
      // See if we have an indirect out parameter...
      if (asImpl().getSendingIndirectOutParameter(pair.first)) {
        return pair.first;
      }

      // If this was not an out parameter, return {}.
      return {};
    }

    // After going over our loop, if result is not SILValue(), then we found
    // that our region is not disconnected due only to a single 'indirect out'
    // parameter. If SILValue() then we had all disconnected values. If we found
    // multiple non-disconnected things, we would have bailed earlier in the
    // loop itself.
    return {};
  }
  
  /// Given the region \p regionOfInOutSendingParam containing the 'inout
  /// sending' parameter \p firstInOutSendingParam, see if that region contains
  /// any other 'inout sending' parameters with greater element numbers than \p
  /// firstInOutSendingParam. If so, place all of the found params into \p
  /// foundInOutSendingParams and return true. Otherwise return false.
  ///
  /// DISCUSSION: The reason why we return all of the found 'inout sending'
  /// params is at this point we do not know if any of the params have
  /// diagnostic behavior reduction. It would not be correct if we returned the
  /// first one and that had that its diagnostic should be ignored but later
  /// ones did not.
  ///
  /// DISCUSSION: The reason why we only place in the elements that have element
  /// numbers greater than \p firstInOutsendingParam is to ensure that we do not
  /// emit diagnostics multiple times for the same variables, one for $VAR1,
  /// $VAR2 and the second for $VAR2, $VAR1.
  bool findOtherInOutSendingParameters(
      Region regionOfInOutSendingParam, Element firstInOutSendingParam,
      SmallVectorImpl<Element> &foundInOutSendingParams) const {
    for (const auto &pair : p.range()) {
      // Skip values that are not in the region or if the value is our
      // firstInOutSendingParam.
      if (pair.second != regionOfInOutSendingParam ||
          pair.first <= firstInOutSendingParam)
        continue;

      auto *value = dyn_cast_or_null<SILFunctionArgument>(
          getRepresentativeValue(pair.first).maybeGetValue());
      if (!value || !value->isInOutSending())
        continue;
      foundInOutSendingParams.push_back(pair.first);
    }

    return foundInOutSendingParams.size();
  }

  bool isTaskIsolatedDerived(Element elt) const {
    return asImpl().isTaskIsolatedDerived(elt);
  }

  /// Call isClosureCaptured on our CRTP subclass.
  bool isClosureCaptured(Element elt, Operand *op) const {
    return asImpl().isClosureCaptured(elt, op);
  }

  /// Some evaluators pass in mock instructions that one cannot call getLoc()
  /// upon. So to allow for this, provide a routine that our impl can override
  /// if they need to.
  static SILLocation getLoc(SILInstruction *inst) { return Impl::getLoc(inst); }

  /// Some evaluators pass in mock operands that one cannot call getLoc()
  /// upon. So to allow for this, provide a routine that our impl can override
  /// if they need to.
  static SILLocation getLoc(Operand *op) { return Impl::getLoc(op); }

  /// Some evaluators pass in mock operands that one cannot call getUser()
  /// upon. So to allow for this, provide a routine that our impl can override
  /// if they need to.
  static SILInstruction *getUser(Operand *op) { return Impl::getUser(op); }

  static SILIsolationInfo getIsolationInfo(const PartitionOp &partitionOp) {
    return Impl::getIsolationInfo(partitionOp);
  }

  /// Some evaluators do not support accessing fields on their SILInstruction
  /// since they just pass in "mocked" SILInstruction. We allow for them to just
  /// return false for this case to prevent dereference issues.
  static bool
  doesParentFunctionHaveSendingResult(const PartitionOp &partitionOp) {
    return Impl::doesFunctionHaveSendingResult(partitionOp);
  }

  std::optional<Element> getElement(SILValue value) const {
    return asImpl().getElement(value);
  }

  SILValue getRepresentative(SILValue value) const {
    return asImpl().getRepresentative(value);
  }

  RepresentativeValue getRepresentativeValue(Element element) const {
    return asImpl().getRepresentativeValue(element);
  }

  /// See if we are assigning an a non-disconnected value into a 'out
  /// sending' parameter. In such a case, we emit a diagnostic.
  ///
  /// Helper used to handle assignment into sending results in the context of
  /// assigns or merges.
  void handleAssignNonDisconnectedIntoSendingResult(const PartitionOp &op) {
    if (!doesParentFunctionHaveSendingResult(op))
      return;

    auto instance = getRepresentativeValue(op.getOpArg1());
    if (!instance)
      return;

    auto *fArg =
        dyn_cast_or_null<SILFunctionArgument>(instance.maybeGetValue());
    if (!fArg || !fArg->getArgumentConvention().isIndirectOutParameter())
      return;

    auto staticRegionIsolation = getIsolationRegionInfo(op.getOpArg2());
    Region srcRegion = p.getRegion(op.getOpArg2());
    auto dynamicRegionIsolation = getIsolationRegionInfo(srcRegion);

    // We can unconditionally getValue here since we can never
    // assign an actor introducing inst.
    auto rep = getRepresentativeValue(op.getOpArg2()).getValue();
    if (dynamicRegionIsolation.isDisconnected() ||
        staticRegionIsolation.isUnsafeNonIsolated()) {
      REGIONBASEDISOLATION_VERBOSE_LOG(
          llvm::dbgs()
          << "    * Note: Eliding assign-into-sending-result error. "
             "Reason: "
          << (dynamicRegionIsolation.isDisconnected()
                  ? "assigned region is disconnected"
                  : "assigned value is nonisolated(unsafe)")
          << "\n");
      return;
    }

    AssignNeverSendableIntoSendingResultError error(
        op, op.getOpArg1(), fArg, op.getOpArg2(), rep, dynamicRegionIsolation,
        getSnapshotForIsolationHistory());
    // This error occurs as a result of applying op, and so we should include
    // its features even though they haven't yet been added to the region.
    error.regionFeatures =
        p.getRegionFeatures(srcRegion) | op.getRegionFeatures();
    handleError(std::move(error));
  }

  /// Apply \p op to the partition op.
  void apply(const PartitionOp &op) {
    if (shouldEmitVerboseLogging()) {
      REGIONBASEDISOLATION_VERBOSE_LOG(llvm::dbgs() << "Applying: ";
                                       op.print(llvm::dbgs()));
      REGIONBASEDISOLATION_VERBOSE_LOG(llvm::dbgs() << "    Before: "; p.print(
          llvm::dbgs(), [&](llvm::raw_ostream &os, Region region) -> bool {
            auto regionInfo = getIsolationRegionInfo(region);
            if (regionInfo.isDisconnected())
              return false;
            regionInfo.printForOneLineLogging(op.getSourceInst()->getFunction(),
                                              os);
            return true;
          }));
    }
    SWIFT_DEFER {
      if (shouldEmitVerboseLogging()) {
        REGIONBASEDISOLATION_VERBOSE_LOG(
            llvm::dbgs() << "    After:  ";
            p.print(llvm::dbgs(), [&](llvm::raw_ostream &os, Region region) {
              auto regionInfo = getIsolationRegionInfo(region);
              if (regionInfo.isDisconnected())
                return false;
              regionInfo.printForOneLineLogging(
                  op.getSourceInst()->getFunction(), os);
              return true;
            }));
      }
      assert(p.is_canonical_correct());
    };

    // Set the boundary so that as we push, this shows when to stop processing
    // for this PartitionOp.
    //
    // For PartitionOps sourced from a specific apply argument operand, prefer
    // the apply's per-argument SILLocation when one is stored. This is the
    // ONLY consumer of those per-argument locations today: the location ends
    // up on a SequenceBoundary node and is read back by the
    // IsolationHistoryNoteEmitter chain walker. When the producer (SILGen)
    // hasn't filled in per-argument locations, getArgumentLoc() falls back to
    // the apply's anchor location, so behavior is unchanged for functions
    // that haven't opted in to isolation-history.
    SILLocation loc = SILLocation::invalid();
    SILInstruction *boundaryInst = nullptr;
    if (op.hasSourceInst()) {
      boundaryInst = op.getSourceInst();
      loc = getLoc(boundaryInst);
    } else if (Operand *srcOp = op.getSourceOp()) {
      boundaryInst = getUser(srcOp);
      loc = getLoc(srcOp);
    }
    p.pushHistorySequenceBoundary(loc, boundaryInst);

    switch (op.getKind()) {
    case PartitionOpKind::AssignDirect: {
      auto destElement = op.getOpArg1();
      auto srcElement = op.getOpArg2();
      assert(p.isTrackingElement(srcElement) &&
             "Assign PartitionOp's source argument should be already tracked");

      // First emit any errors if we are assigning a non-disconnected thing into
      // a sending result.
      handleAssignNonDisconnectedIntoSendingResult(op);

      // Check if our actual destElement is directly actor isolated in a way
      // that does not match our srcElement's region. In that case, the memory
      // itself is actor isolated and we have to emit an incompatible merge
      // error.
      auto destIsolation = getIsolationRegionInfo(destElement);
      auto srcRegIsolation = getIsolationRegionInfo(p.getRegion(srcElement));
      if (!srcRegIsolation.merge(destIsolation)) {
        // If we are not tracking dest yet, we need to start tracking it. We do
        // not need to do this in the general case since the assign will handle
        // it. But since we are not assigning, we need to do this now.
        if (!p.isTrackingElement(destElement)) {
          p.trackNewElement(destElement);
        }

        // See if either of our elements are nonisolated(unsafe). In such a
        // case, we need to avoid emitting the error. We still do not merge
        // since regions can only have one isolation and we would break that
        // invariant when looking at other values in the region that are not
        // marked as nonisolated(unsafe).
        if (getIsolationRegionInfo(srcElement).isUnsafeNonIsolated() ||
            getIsolationRegionInfo(destElement).isUnsafeNonIsolated()) {
          REGIONBASEDISOLATION_VERBOSE_LOG(
              llvm::dbgs() << "    * Note: Eliding merge error. Reason: "
                              "src or dest element is nonisolated(unsafe)\n");
          return;
        }
        return handleError(IncompatibleRegionMergeError(
            op, srcElement, srcRegIsolation, destElement, destIsolation,
            RegionMergeReason::Assign, getSnapshotForIsolationHistory()));
      }

      // Then perform the actual assignment.
      //
      // NOTE: This does not emit any errors on purpose. We rely on requires and
      // other instructions to emit errors.
      p.assignElement(destElement, srcElement);
      return;
    }
    case PartitionOpKind::AssignIndirect: {
      auto destElement = op.getOpArg1();
      auto srcElement = op.getOpArg2();
      assert(p.isTrackingElement(destElement) &&
             "Assign PartitionOp's dest argument should be already tracked");
      assert(p.isTrackingElement(srcElement) &&
             "Assign PartitionOp's source argument should be already tracked");

      // First emit any errors if we are assigning a non-disconnected thing into
      // a sending result.
      handleAssignNonDisconnectedIntoSendingResult(op);

      // Check if our actual destElement is directly actor isolated in a way
      // that does not match our srcElement's region. In that case, the memory
      // itself is actor isolated and we have to emit an incompatible merge
      // error.
      auto destIsolation = getIsolationRegionInfo(destElement);
      auto srcRegIsolation = getIsolationRegionInfo(p.getRegion(srcElement));
      if (!srcRegIsolation.merge(destIsolation)) {
        // See if either of our elements are nonisolated(unsafe). In such a
        // case, we need to avoid emitting the error. We still do not merge
        // since regions can only have one isolation and we would break that
        // invariant when looking at other values in the region that are not
        // marked as nonisolated(unsafe).
        if (getIsolationRegionInfo(srcElement).isUnsafeNonIsolated() ||
            getIsolationRegionInfo(destElement).isUnsafeNonIsolated()) {
          REGIONBASEDISOLATION_VERBOSE_LOG(
              llvm::dbgs() << "    * Note: Eliding merge error. Reason: "
                              "src or dest element is nonisolated(unsafe)\n");
          return;
        }
        return handleError(IncompatibleRegionMergeError(
            op, srcElement, srcRegIsolation, destElement, destIsolation,
            RegionMergeReason::Assign, getSnapshotForIsolationHistory()));
      }

      // Create extra region for our dest and merge it into dest's region.
      auto oldValueElement = op.getOpArg3();
      p.trackNewElement(oldValueElement);
      p.merge(destElement, oldValueElement);

      // Then perform the actual assignment.
      //
      // NOTE: This does not emit any errors on purpose. We rely on requires and
      // other instructions to emit errors.
      p.assignElement(destElement, srcElement);
      return;
    }
    case PartitionOpKind::AssignFresh: {
      p.trackNewElement(op.getOpArg1());
      return;
    }
    case PartitionOpKind::Send: {
      // NOTE: We purposely do not check here if the value has already been
      // sent. Callers are expected to put a require for that purpose. This
      // ensures that if we pass the same argument multiple times to the same
      // sending function as weakly sent arguments, we do not get an
      // error.
      assert(p.isTrackingElement(op.getOpArg1()) &&
             "Send PartitionOp's argument should already be tracked");

      // Before we do any further work, see if we have a nonisolated(unsafe)
      // element. In such a case, this is also not a real send point.
      Element sentElement = op.getOpArg1();
      if (getIsolationRegionInfo(sentElement).isUnsafeNonIsolated()) {
        REGIONBASEDISOLATION_VERBOSE_LOG(
            llvm::dbgs() << "    * Note: Eliding send. Reason: "
                            "sent element is nonisolated(unsafe)\n");
        return;
      }

      // Otherwise, we need to merge our isolation region info with the
      // isolation region info of everything else in our region. This is the
      // dynamic isolation region info found by the dataflow.
      Region sentRegion = p.getRegion(sentElement);
      bool regionHasClosureCapturedElt = false;
      SILDynamicMergedIsolationInfo sentRegionIsolation;

      // TODO: Today we only return the first element in our region that has
      // some form of isolation. This causes us to in the case of sending
      // partial_applies to only emit a diagnostic for the first element in the
      // capture list of the partial_apply. If we returned a list of potential
      // errors... we could emit the error for each capture individually.
      auto pairOpt = getIsolationRegionInfo(sentRegion, op.getSourceOp());
      if (!pairOpt) {
        return handleError(UnknownCodePatternError(op));
      }
      std::tie(sentRegionIsolation, regionHasClosureCapturedElt) = *pairOpt;

      auto calleeIsolationInfo = getIsolationInfo(op);
      bool sendDespiteMatchingIsolation = op.getOptions().contains(
          PartitionOp::Flag::SendDespiteMatchingIsolation);

      // If our callee and region are both actor isolated and part of the same
      // isolation domain, do not treat this as a send.
      if (!sendDespiteMatchingIsolation &&
          calleeIsolationInfo.isActorIsolated() &&
          sentRegionIsolation.hasSameIsolation(calleeIsolationInfo)) {
        REGIONBASEDISOLATION_VERBOSE_LOG(
            llvm::dbgs() << "    * Note: Eliding send. Reason: "
                            "callee and sent region share actor isolation\n");
        return;
      }

      // At this point, check if our sent value is not disconnected. If so, emit
      // a sent never sendable helper.
      if (sentRegionIsolation && !sentRegionIsolation.isDisconnected()) {
        return handleSentNeverSendableHelper(op, op.getOpArg1(),
                                             sentRegionIsolation);
      }

      // Next see if we are disconnected and have the same isolation. In such a
      // case, if we are not marked explicitly as sending, we do not send
      // since the disconnected value is allowed to be resued after we
      // return. If we are passed as a sending parameter, or sent despite
      // matching isolation, we cannot do this.
      if (!sendDespiteMatchingIsolation) {
        if (auto *sourceInst = Impl::getSourceInst(op)) {
          if (auto fas = FullApplySite::isa(sourceInst);
              (!fas || !fas.isSending(*op.getSourceOp())) &&
              sentRegionIsolation.isDisconnected() && calleeIsolationInfo &&
              sentRegionIsolation.hasSameIsolation(calleeIsolationInfo)) {
            REGIONBASEDISOLATION_VERBOSE_LOG(
                llvm::dbgs()
                << "    * Note: Eliding send. Reason: disconnected value with "
                   "matching isolation passed to a non-sending parameter\n");
            return;
          }
        }
      }

      // Mark op.getOpArg1() as sent.
      SendingOperandState &state = operandToStateMap.get(op.getSourceOp());
      state.isClosureCaptured |= regionHasClosureCapturedElt;
      state.sentDespiteMatchingIsolation |= sendDespiteMatchingIsolation;
      if (!state.merge(sentRegionIsolation)) {
        handleError(UnknownCodePatternError(op));
      }
      assert(state.isolationInfo && "Cannot have unknown");
      auto *ptrSet = ptrSetFactory.get(op.getSourceOp());
      p.markSent(op.getOpArg1(), ptrSet);
      return;
    }
    case PartitionOpKind::UndoSend: {
      assert(p.isTrackingElement(op.getOpArg1()) &&
             "UndoSend PartitionOp's argument should already be tracked");

      // Mark op.getOpArg1() as not sent.
      p.undoSend(op.getOpArg1());
      return;
    }
    case PartitionOpKind::Merge: {
      auto destElement = op.getOpArg1();
      auto srcElement = op.getOpArg2();
      assert(p.isTrackingElement(destElement) &&
             p.isTrackingElement(srcElement) &&
             "Merge PartitionOp's arguments should already be tracked");

      // Emit an error if we are assigning a non-disconnected thing into a
      // sending result.
      handleAssignNonDisconnectedIntoSendingResult(op);

      // Check if we can merge our two regions successfully. If we cannot, we
      // need to emit an error and not perform the actual merge.
      auto destRegIsolation = getIsolationRegionInfo(p.getRegion(destElement));
      auto srcRegIsolation = getIsolationRegionInfo(p.getRegion(srcElement));
      if (!destRegIsolation.merge(srcRegIsolation)) {
        // See if either of our elements are nonisolated(unsafe). In such a
        // case, we need to avoid emitting the error. We still do not merge
        // since regions can only have one isolation and we would break that
        // invariant when looking at other values in the region that are not
        // marked as nonisolated(unsafe).
        if (getIsolationRegionInfo(srcElement).isUnsafeNonIsolated() ||
            getIsolationRegionInfo(destElement).isUnsafeNonIsolated()) {
          REGIONBASEDISOLATION_VERBOSE_LOG(
              llvm::dbgs() << "    * Note: Eliding merge error. Reason: "
                              "src or dest element is nonisolated(unsafe)\n");
          return;
        }
        return handleError(IncompatibleRegionMergeError(
            op, srcElement, srcRegIsolation, destElement, destRegIsolation,
            op.getRegionMergeReason(), getSnapshotForIsolationHistory()));
      }

      // Then perform the actual merge.
      p.merge(srcElement, destElement);
      p.addRegionFeatures(destElement, op.getRegionFeatures());
      return;
    }
    case PartitionOpKind::Require:
      assert(p.isTrackingElement(op.getOpArg1()) &&
             "Require PartitionOp's argument should already be tracked");
      if (auto *sentOperandSet = p.getSentOperandSet(op.getOpArg1())) {
        for (auto sentOperand : sentOperandSet->data()) {
          handleLocalUseAfterSendHelper(op, op.getOpArg1(), sentOperand);
        }
      }
      return;
    case PartitionOpKind::InOutSendingAtFunctionExit: {
      assert(p.isTrackingElement(op.getOpArg1()) &&
             "Require PartitionOp's argument should already be tracked");

      // First check if the region of our 'inout sending' element has been
      // sent. In that case, we emit a special error so that the user knows that
      // they need to reinitialize the 'inout sending' parameter.
      if (auto *sentOperandSet = p.getSentOperandSet(op.getOpArg1())) {
        for (auto sentOperand : sentOperandSet->data()) {
          InOutSendingNotInitializedAtExitError error(op, op.getOpArg1(),
                                                      sentOperand);
          error.regionFeatures = p.getRegionFeatures(op.getOpArg1());
          handleError(std::move(error));
        }
        return;
      }

      // If we were not sent, check if our region is not disconnected. If so,
      // error since we need a disconnected value in the inout parameter.
      Region inoutSendingRegion = p.getRegion(op.getOpArg1());
      auto dynamicRegionIsolation = getIsolationRegionInfo(inoutSendingRegion);

      // If we failed to merge emit an unknown pattern error so we fail.
      if (!dynamicRegionIsolation) {
        handleError(UnknownCodePatternError(op));
        return;
      }

      auto handleDirectReturn = [&]() -> bool {
        bool emittedDiagnostic = false;

        // For each value we are returning...
        for (auto value : op.getSourceInst()->getOperandValues()) {
          // Find its element and check if that element is in the same region as
          // our inout sending param...
          auto elt = asImpl().getElement(value);
          if (!elt || inoutSendingRegion != p.getRegion(*elt))
            continue;

          emittedDiagnostic = true;
          // Then check if our element is the same as our inoutSendingParam. In
          // that case, we emit a special error that only refers to the
          // inoutSendingParam as one entity.
          //
          // NOTE: This is taking advantage of us looking through loads when
          // determining element identity. When that changes, this code will
          // need to be updated to look through loads.
          if (*elt == op.getOpArg1()) {
            InOutSendingReturnedError error(op, op.getOpArg1(),
                                            dynamicRegionIsolation,
                                            getSnapshotForIsolationHistory());
            error.regionFeatures = p.getRegionFeatures(inoutSendingRegion);
            handleError(std::move(error));
            continue;
          }

          // Otherwise, we need to refer to a different value in the same region
          // as the 'inout sending' parameter. Emit a special error. For that.
          InOutSendingReturnedError error(op, op.getOpArg1(), *elt,
                                          dynamicRegionIsolation,
                                          getSnapshotForIsolationHistory());
          error.regionFeatures = p.getRegionFeatures(inoutSendingRegion);
          handleError(std::move(error));
        }

        return emittedDiagnostic;
      };

      // Then check if our region isolated value is not disconnected...
      if (!dynamicRegionIsolation.isDisconnected()) {
        // Before we emit the more general "inout sending" not disconnected at
        // exit error... check if our dynamic region isolation is not
        // disconnected since it is in the same region an out parameter. In that
        // case we want to emit a special 'cannot return value' error.
        //
        // This handles task-isolated captures.
        if (auto outParam =
                findNonDisconnectedOutParameterInRegion(inoutSendingRegion)) {
          InOutSendingReturnedError error(
              op, op.getOpArg1(), getElement(outParam).value(),
              dynamicRegionIsolation, getSnapshotForIsolationHistory());
          error.regionFeatures = p.getRegionFeatures(inoutSendingRegion);
          handleError(std::move(error));
          return;
        }

        // If we did not have an out parameter, see if we are returning a
        // value that is in the region as our 'inout sending' parameter.
        if (handleDirectReturn())
          return;

        // Otherwise, we emit the normal not disconnected at exit error.
        InOutSendingNotDisconnectedAtExitError error(
            op, op.getOpArg1(), dynamicRegionIsolation,
            getSnapshotForIsolationHistory());
        error.regionFeatures = p.getRegionFeatures(inoutSendingRegion);
        handleError(std::move(error));
        return;
      }

      // Ok, we have a disconnected value. First check if we have two 'inout
      // sending' values in the same region. We want the two values to still be
      // in different regions in the caller.
      SmallVector<Element, 1> foundInOutSendingElts;
      if (findOtherInOutSendingParameters(inoutSendingRegion, op.getOpArg1(),
                                          foundInOutSendingElts)) {
        InOutSendingParametersInSameRegionError error(
            op, op.getOpArg1(), std::move(foundInOutSendingElts),
            getSnapshotForIsolationHistory());
        error.regionFeatures = p.getRegionFeatures(inoutSendingRegion);
        handleError(std::move(error));
        return;
      }

      // Finally we could still be returning a disconnected value in the same
      // region as an 'inout sending' parameter. We cannot allow that since the
      // caller considers 'inout sending' values to be in their own region on
      // function return. So it would assume that it could potentially send the
      // value in the 'inout sending' parameter and the return value to
      // different isolation domains... allowing for races.

      // Even though we are disconnected, see if our SILFunction has an actor
      // isolation. In that case, we want to use that since the direct return
      // value will be inferred in the caller to have that isolation.
      if (auto isolation = SILIsolationInfo::getFunctionIsolation(
              op.getSourceInst()->getFunction())) {
        dynamicRegionIsolation = {isolation};
      }

      // Then check if we have a sending out parameter. This will actually be
      // disconnected unlike most other out parameters that are
      // task-isolated. So it will look like we have a disconnected value, but
      // we do not want to allow for an 'inout sending' parameter to also be
      // returned as a 'sending' result since it would potentially allow for
      // them to be send separately.
      if (auto outParam =
          findSendingOutParameterInRegion(inoutSendingRegion)) {
        InOutSendingReturnedError error(op, op.getOpArg1(), outParam.value(),
                                        dynamicRegionIsolation,
                                        getSnapshotForIsolationHistory());
        error.downgradeToWarning = true;
        error.regionFeatures = p.getRegionFeatures(inoutSendingRegion);
        handleError(std::move(error));
        return;
      }

      // If we did not, then handle the direct return case.
      if (!handleDirectReturn()) {
        REGIONBASEDISOLATION_VERBOSE_LOG(
            llvm::dbgs()
            << "    * Note: Accepting disconnected 'inout sending' value at "
               "exit. Reason: no conflicting return value in the same "
               "region\n");
      }
      return;
    }
    case PartitionOpKind::UnknownPatternError:
      // Begin tracking the specified element in case we have a later use.
      p.trackNewElement(op.getOpArg1());

      // Then emit an unknown code pattern error.
      return handleError(UnknownCodePatternError(op));

    case PartitionOpKind::NonSendableIsolationCrossingResult: {
      // Then emit the error.
      return handleError(
          NonSendableIsolationCrossingResultError(op, op.getOpArg1()));
    }
    case PartitionOpKind::AssignFreshAssign:
      assert(p.isTrackingElement(op.getOpArg2()) &&
             "Source argument should be already tracked");
      p.trackNewElement(op.getOpArg1());
      p.assignElement(op.getOpArg1(), op.getOpArg2());
      return;
    }
    llvm_unreachable("Covered switch isn't covered?!");
  }

  void apply(std::initializer_list<PartitionOp> ops) {
    for (auto &o : ops)
      apply(o);
  }

  /// Provides a way for subclasses to disable the error squelching
  /// functionality.
  ///
  /// Used by the unittests.
  bool shouldTryToSquelchErrors() const {
    return asImpl().shouldTryToSquelchErrors();
  }

private:
  /// A snapshot of the working partition for a later isolation-history walk, or
  /// None when history recording is off for this function.
  ///
  /// Copying a Partition copies its element-to-region map, so an error that
  /// will never have its history rewound should not pay for one. The immutable
  /// history node chain itself is shared, not copied.
  std::optional<Partition> getSnapshotForIsolationHistory() const {
    if (!p.isRecordingIsolationHistory())
      return {};
    return p;
  }

  /// To work around not having isolation in interface types, the type checker
  /// inserts casts and other AST nodes that are used to enrich the AST with
  /// isolation information. This results in Sendable functions being
  /// wrapped/converted/etc in ways that hide the Sendability. This helper looks
  /// through these conversions/wrappers/thunks to see if the original
  /// underlying function is Sendable.
  ///
  /// The two ways this can happen is that we either get an actual function_ref
  /// that is Sendable or we get a convert function with a Sendable operand.
  bool isHiddenSendableFunctionType(SILValue equivalenceClassRep) const {
    SILValue valueToTest = equivalenceClassRep;
    while (true) {
      if (auto *pai = dyn_cast<PartialApplyInst>(valueToTest)) {
        if (auto *calleeFunction = pai->getCalleeFunction()) {
          if (pai->getNumArguments() >= 1 &&
              pai->getArgument(0)->getType().isFunction() &&
              calleeFunction->isThunk()) {
            valueToTest = pai->getArgument(0);
            continue;
          }

          if (calleeFunction->getLoweredFunctionType()->isSendable())
            return true;
        }
      }

      if (auto *i = dyn_cast<ThinToThickFunctionInst>(valueToTest)) {
        valueToTest = i->getOperand();
        continue;
      }
      if (auto *i = dyn_cast<ConvertEscapeToNoEscapeInst>(valueToTest)) {
        valueToTest = i->getOperand();
        continue;
      }
      break;
    }

    if (auto *fn = dyn_cast<FunctionRefInst>(valueToTest))
      return fn->getReferencedFunction()->getLoweredFunctionType()->isSendable();

    auto *cvi = dyn_cast<ConvertFunctionInst>(valueToTest);
    if (!cvi)
      return false;

    return cvi->getOperand()->getType().isSendable(
        equivalenceClassRep->getFunction());
  }

  // Private helper that squelches the error if our send instruction and our use
  // have the same isolation.
  void handleLocalUseAfterSendHelper(const PartitionOp &op, Element elt,
                                     Operand *sentOp) {
    if (shouldTryToSquelchErrors()) {
      if (SILValue equivalenceClassRep = getRepresentative(sentOp->get())) {

        // If we have a temporary that is initialized with an unsafe nonisolated
        // value... squelch the error like if we were that value.
        //
        // TODO: This goes away with opaque values.
        if (auto *asi = dyn_cast<AllocStackInst>(equivalenceClassRep)) {
          if (SILValue value = getInitOfTemporaryAllocStack(asi)) {
            if (auto elt = getElement(value)) {
              SILIsolationInfo eltIsolationInfo = getIsolationRegionInfo(*elt);
              if (eltIsolationInfo.isUnsafeNonIsolated()) {
                REGIONBASEDISOLATION_VERBOSE_LOG(
                    llvm::dbgs()
                    << "    * Note: Suppressing LocalUseAfterSend error. "
                       "Reason: "
                       "temporary alloc_stack initialized with unsafe "
                       "nonisolated value\n");
                return;
              }
            }
          }
        }

        // See if we have a convert function from a `@Sendable` type. In this
        // case, we want to squelch the error.
        if (isHiddenSendableFunctionType(equivalenceClassRep)) {
          REGIONBASEDISOLATION_VERBOSE_LOG(
              llvm::dbgs()
              << "    * Note: Suppressing LocalUseAfterSend error. Reason: "
                 "hidden sendable function type\n");
          return;
        }
      }

      // If our instruction does not have any isolation info associated with it,
      // it must be nonisolated. See if our function has a matching isolation to
      // our sent operand. If so, we can squelch this, unless the operand was
      // sent despite the matching isolation.
      auto functionIsolation =
          sentOp->getUser()->getFunction()->getActorIsolation();
      if (functionIsolation.isActorIsolated() &&
          !operandToStateMap.get(sentOp).sentDespiteMatchingIsolation &&
          SILIsolationInfo::get(sentOp->getUser())
              .hasSameIsolation(functionIsolation)) {
        REGIONBASEDISOLATION_VERBOSE_LOG(
            llvm::dbgs()
            << "    * Note: Suppressing LocalUseAfterSend error. Reason: "
               "function isolation matches sent operand isolation\n");
        return;
      }
    }

    // Ok, we actually need to emit a call to the callback.
    LocalUseAfterSendError error(op, elt, sentOp);
    error.regionFeatures = p.getRegionFeatures(elt);
    return handleError(std::move(error));
  }

  // Private helper that squelches the error if our send instruction and our
  // use have the same isolation.
  void handleSentNeverSendableHelper(
      const PartitionOp &op, Element elt,
      SILDynamicMergedIsolationInfo dynamicMergedIsolationInfo) {
    if (shouldTryToSquelchErrors()) {
      if (SILValue equivalenceClassRep =
              getRepresentative(op.getSourceOp()->get())) {
        // If we have a temporary that is initialized with an unsafe nonisolated
        // value... squelch the error like if we were that value.
        //
        // TODO: This goes away with opaque values.
        if (auto *asi = dyn_cast<AllocStackInst>(equivalenceClassRep)) {
          if (SILValue value = getInitOfTemporaryAllocStack(asi)) {
            if (auto elt = getElement(value)) {
              SILIsolationInfo eltIsolationInfo = getIsolationRegionInfo(*elt);
              if (eltIsolationInfo.isUnsafeNonIsolated()) {
                REGIONBASEDISOLATION_VERBOSE_LOG(
                    llvm::dbgs()
                    << "    * Note: Suppressing SentNeverSendable error. "
                       "Reason: temporary alloc_stack initialized with unsafe "
                       "nonisolated value\n");
                return;
              }
            }
          }
        }

        // See if we have a convert function from a `@Sendable` type. In this
        // case, we want to squelch the error.
        if (isHiddenSendableFunctionType(equivalenceClassRep)) {
          REGIONBASEDISOLATION_VERBOSE_LOG(
              llvm::dbgs()
              << "    * Note: Suppressing SentNeverSendable error. Reason: "
                 "hidden sendable function type\n");
          return;
        }
      }
    }

    // Ok, we actually need to emit a call to the callback.
    SentNeverSendableError error(op, elt, dynamicMergedIsolationInfo,
                                 getSnapshotForIsolationHistory());
    error.regionFeatures = p.getRegionFeatures(elt);
    return handleError(std::move(error));
  }
};

/// A base implementation that can be used to default initialize CRTP
/// subclasses. Only used to implement base functionality for subclass
/// CRTPs. For true basic evaluation, use PartitionOpEvaluatorBasic below.
template <typename Subclass>
struct PartitionOpEvaluatorBaseImpl : PartitionOpEvaluator<Subclass> {
  using Element = PartitionPrimitives::Element;
  using Region = PartitionPrimitives::Region;
  using SendingOperandSetFactory = Partition::SendingOperandSetFactory;
  using Super = PartitionOpEvaluator<Subclass>;

  PartitionOpEvaluatorBaseImpl(Partition &workingPartition,
                               SendingOperandSetFactory &ptrSetFactory,
                               SendingOperandToStateMap &operandToStateMap)
      : Super(workingPartition, ptrSetFactory, operandToStateMap) {}

  /// Should we emit extra verbose logging statements when evaluating
  /// PartitionOps.
  bool shouldEmitVerboseLogging() const { return true; }

  /// This is used to determine if an element is actor derived. If we determine
  /// that a region containing such an element is sent, we emit an error since
  /// actor regions cannot be sent.
  bool isActorDerived(Element elt) const { return false; }

  /// This is used to determine if an element is in the same region as a task
  /// isolated value.
  bool isTaskIsolatedDerived(Element elt) const { return false; }

  /// If \p elt maps to a representative that is an indirect out parameter,
  /// return that value.
  SILValue getIndirectOutParameter(Element elt) const { return {}; }

  /// If \p elt maps to a representative that is a sending indirect out parameter,
  /// return that value.
  SILValue getSendingIndirectOutParameter(Element elt) const { return {}; }
  
  /// If \p elt maps to a representative that is an 'inout sending' parameter
  /// that returns that value.
  SILValue getInOutSendingParameter(Element elt) const { return {}; }

  /// By default, do nothing upon error.
  void handleError(PartitionOpError &&error) {}

  /// Returns the information about \p elt's isolation that we ascertained from
  /// SIL and the AST.
  SILIsolationInfo getIsolationRegionInfo(Element elt) const {
    return SILIsolationInfo();
  }

  /// If we are able to, return the element associated with \p value. If
  /// unsupported, returns none.
  std::optional<Element> getElement(SILValue value) const { return {}; }

  /// If supported, returns the representative in \p value's equivalence
  /// class. Returns an empty SILValue if this is unsupported or if it does not
  /// have one.
  SILValue getRepresentative(SILValue value) const { return SILValue(); }

  RepresentativeValue getRepresentativeValue(Element element) const {
    return RepresentativeValue();
  }

  /// Check if the representative value of \p elt is closure captured at \p
  /// op.
  ///
  /// NOTE: We actually just use the user of \p op in our callbacks. The reason
  /// why we do not just pass in that SILInstruction is that then we would need
  /// to access the instruction in the evaluator which creates a problem when
  /// since the operand we pass in is a dummy operand.
  bool isClosureCaptured(Element elt, Operand *op) const { return false; }

  /// By default squelch errors.
  bool shouldTryToSquelchErrors() const { return true; }

  static SILLocation getLoc(SILInstruction *inst) { return inst->getLoc(); }
  static SILLocation getLoc(Operand *op) {
    // For PartitionOps sourced from a specific apply argument operand, prefer
    // the apply's per-argument SILLocation when one is stored. This is the
    // ONLY consumer of those per-argument locations today: the location ends
    // up on a SequenceBoundary node and is read back by the
    // IsolationHistoryNoteEmitter chain walker. When the producer (SILGen)
    // hasn't filled in per-argument locations, getArgumentLoc() falls back to
    // the apply's anchor location, so behavior is unchanged for functions
    // that haven't opted in to isolation-history.
    if (auto as = ApplySite::isa(op->getUser());
        as && as.isArgumentOperand(*op))
      return as.getArgumentLoc(op);
    return op->getUser()->getLoc();
  }
  static SILInstruction *getUser(Operand *op) { return op->getUser(); }
  static SILInstruction *getSourceInst(const PartitionOp &partitionOp) {
    return partitionOp.getSourceInst();
  }
  static SILIsolationInfo getIsolationInfo(const PartitionOp &partitionOp) {
    return SILIsolationInfo::get(partitionOp.getSourceInst());
  }
  static bool doesFunctionHaveSendingResult(const PartitionOp &partitionOp) {
    return partitionOp.getSourceInst()
        ->getFunction()
        ->getLoweredFunctionType()
        ->hasSendingResult();
  }
};

/// A subclass of PartitionOpEvaluatorBaseImpl that doesn't have any special
/// behavior.
struct PartitionOpEvaluatorBasic final
    : PartitionOpEvaluatorBaseImpl<PartitionOpEvaluatorBasic> {
  PartitionOpEvaluatorBasic(Partition &workingPartition,
                            SendingOperandSetFactory &ptrSetFactory,
                            SendingOperandToStateMap &operandToStateMap)
      : PartitionOpEvaluatorBaseImpl(workingPartition, ptrSetFactory,
                                     operandToStateMap) {}
};

} // namespace swift

namespace llvm {

inline llvm::raw_ostream &operator<<(llvm::raw_ostream &os,
                                     const swift::RepresentativeValue &value) {
  value.print(os);
  return os;
}

template <>
struct DenseMapInfo<swift::RepresentativeValue> {
  using RepresentativeValue = swift::RepresentativeValue;
  using InnerType = RepresentativeValue::InnerType;
  using InnerDenseMapInfo = DenseMapInfo<InnerType>;

  static unsigned getHashValue(RepresentativeValue value) {
    return InnerDenseMapInfo::getHashValue(value.value);
  }

  static bool isEqual(RepresentativeValue LHS, RepresentativeValue RHS) {
    return InnerDenseMapInfo::isEqual(LHS.value, RHS.value);
  }
};

} // namespace llvm

#endif // SWIFT_PARTITIONUTILS_H
