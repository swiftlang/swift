//===--- MetadataReaderTest.cpp -------------------------------------------===//
//
// This source file is part of the Swift.org open source project
//
// Copyright (c) 2014 - 2026 Apple Inc. and the Swift project authors
// Licensed under Apache License v2.0 with Runtime Library Exception
//
// See https://swift.org/LICENSE.txt for license information
// See https://swift.org/CONTRIBUTORS.txt for the list of Swift project authors
//
//===----------------------------------------------------------------------===//

#include "swift/Remote/MetadataReader.h"
#include "swift/Remote/MemoryReader.h"
#include "swift/Demangling/Demangle.h"
#include "swift/Demangling/Demangler.h"
#include "gtest/gtest.h"

#include <cstring>
#include <map>
#include <vector>

using namespace swift;
using namespace swift::remote;
using namespace swift::Demangle;

namespace {

/// A MemoryReader that serves pre-configured memory regions and can return
/// symbols for specific addresses, enabling tests that exercise MetadataReader
/// code paths without requiring a real remote process.
class MockMemoryReader final : public MemoryReader {
public:
  /// Register a block of bytes at the given address.
  void addMemory(uint64_t address, const void *data, size_t size) {
    auto &vec = Memory[address];
    vec.resize(size);
    memcpy(vec.data(), data, size);
  }

  /// Register a symbol for resolvePointerAsSymbol at the given address.
  void addResolveSymbol(uint64_t address, std::string symbol) {
    ResolveSymbols[address] = std::move(symbol);
  }

  /// The total number of string bytes, including terminators, handed out by
  /// readString.
  uint64_t getStringBytesRead() const { return StringBytesRead; }

private:
  std::map<uint64_t, std::vector<uint8_t>> Memory;
  std::map<uint64_t, std::string> ResolveSymbols;
  uint64_t StringBytesRead = 0;

  /// Find the registered block containing the address, returning a pointer to
  /// that address and the number of bytes remaining in the block.
  std::pair<const uint8_t *, size_t> lookup(uint64_t address) const {
    auto it = Memory.upper_bound(address);
    if (it == Memory.begin())
      return {nullptr, 0};
    --it;
    uint64_t offset = address - it->first;
    if (offset >= it->second.size())
      return {nullptr, 0};
    return {it->second.data() + offset, it->second.size() - offset};
  }

  bool queryDataLayout(DataLayoutQueryType type, void *inBuffer,
                       void *outBuffer) override {
    switch (type) {
    case DLQ_GetPointerSize: {
      *static_cast<uint8_t *>(outBuffer) = 8;
      return true;
    }
    case DLQ_GetSizeSize: {
      *static_cast<uint8_t *>(outBuffer) = 8;
      return true;
    }
    case DLQ_GetPtrAuthMask: {
      *static_cast<uint64_t *>(outBuffer) = ~uint64_t(0);
      return true;
    }
    case DLQ_GetObjCReservedLowBits: {
      *static_cast<uint8_t *>(outBuffer) = 0;
      return true;
    }
    case DLQ_GetLeastValidPointerValue: {
      *static_cast<uint64_t *>(outBuffer) = 0x1000;
      return true;
    }
    case DLQ_GetObjCInteropIsEnabled:
      return false;
    }
    return false;
  }

  RemoteAddress getSymbolAddress(const std::string &name) override {
    return RemoteAddress();
  }

  bool readString(RemoteAddress address, std::string &dest) override {
    auto found = lookup(address.getRawAddress());
    if (!found.first)
      return false;
    const char *data = reinterpret_cast<const char *>(found.first);
    size_t len = strnlen(data, found.second);
    dest.assign(data, len);
    StringBytesRead += len + 1;
    return true;
  }

  ReadBytesResult readBytes(RemoteAddress address, uint64_t size) override {
    auto found = lookup(address.getRawAddress());
    if (!found.first)
      return ReadBytesResult();
    if (size > found.second)
      return ReadBytesResult();
    void *buf = malloc(size);
    memcpy(buf, found.first, size);
    return ReadBytesResult(buf,
                           [](const void *p) { free(const_cast<void *>(p)); });
  }

  std::optional<RemoteAbsolutePointer>
  resolvePointerAsSymbol(RemoteAddress address) override {
    auto it = ResolveSymbols.find(address.getRawAddress());
    if (it != ResolveSymbols.end())
      return RemoteAbsolutePointer(it->second, 0, address);
    return std::nullopt;
  }
};

/// A minimal builder type that satisfies MetadataReader's template
/// requirements. None of these types are exercised by the code under test.
struct StubBuilder {
  using BuiltType = const void *;
  using BuiltTypeDecl = const void *;
  using BuiltProtocolDecl = const void *;
  using BuiltRequirement = std::monostate;
  using BuiltSubstitution = std::monostate;
  using BuiltSubstitutionMap = std::monostate;
  using BuiltGenericSignature = const void *;
};

using Runtime = External<NoObjCInterop<RuntimeTarget<8>>>;
using TestMetadataReader = MetadataReader<Runtime, StubBuilder>;

} // end anonymous namespace

// Test that DemangleInitRAII correctly saves and restores the Words[] array
// across nested demangle calls.
//
// When the demangler hits a symbolic reference during demangleType, the
// resolver calls buildContextManglingForSymbol → dem.demangleSymbol(symbol)
// on the same Demangler instance. The inner demangleSymbol processes
// identifiers that populate Words[] with StringRefs into its own Text
// buffer. DemangleInitRAII must save and restore Words[] so the outer
// demangling's word substitutions still reference the correct strings.
//
// Consider a Swift program with types whose mangled names use word
// substitutions and symbolic references:
//
//   // SomeModule
//   struct SomeType<T> { var field: T }
//
//   // OtherModule (compiled separately, referenced via symbolic ref)
//   struct OtherType { ... }
//
//   // A field of type SomeModule.SomeType<OtherModule.OtherType>
//   // The field's type reference in the reflection metadata is mangled as:
//   //   10SomeModule 8SomeType V y \x01<symref> 05OtherD0 V G
//   //
//   // The demangler splits identifiers into words at camelCase boundaries
//   // (see docs/ABI/Mangling.rst). "SomeModule" produces Words[0]="Some",
//   // Words[1]="Module". "SomeType" produces Words[2]="Some",
//   // Words[3]="Type". \x01<symref> is a symbolic reference to
//   // OtherModule's context descriptor. "05OtherD0" reconstructs
//   // "OtherType" using word substitution 'D' = Words[3] = "Type".
TEST(MetadataReader, WordsArraySavedAcrossNestedDemangle) {
  auto reader = std::make_shared<MockMemoryReader>();

  // Mangled type (see breakdown above):
  //   10SomeModule 8SomeType V y \x01<offset> 05OtherD0 V G \0
  const uint64_t mangledNameAddr = 0x5000;
  const uint64_t symbolicRefTarget = 0x5100;

  // The \x01 byte is at index 23 ("10SomeModule8SomeTypeVy" = 23 bytes).
  // The resolver computes: remoteAddress = (mangledNameAddr + 24) + offset.
  int32_t offset = symbolicRefTarget - (mangledNameAddr + 24);

  uint8_t mangledName[40];
  const char *prefix = "10SomeModule8SomeTypeVy";
  memcpy(&mangledName[0], prefix, 23);
  mangledName[23] = 0x01; // direct context symbolic reference
  memcpy(&mangledName[24], &offset, 4);
  const char *suffix = "05OtherD0VG";
  memcpy(&mangledName[28], suffix, 12); // includes NUL terminator

  reader->addMemory(mangledNameAddr, mangledName, sizeof(mangledName));

  // getSymbol(symbolicRefTarget) returns the nominal type descriptor for
  // OtherModule.OtherType. The resolver creates a ParentContextDescriptorRef
  // and calls dem.demangleSymbol() on its string, which is the nested
  // demangle call whose Words[] must not leak into the outer context.
  const char *otherModuleDescriptor = "$s11OtherModule9OtherTypeVMn";
  reader->addResolveSymbol(symbolicRefTarget, otherModuleDescriptor);

  TestMetadataReader metadataReader(reader);
  Demangler dem;

  // The word substitution 'D' in "05OtherD0" references Words[3].
  // If Words[] is correctly saved/restored across the nested demangle,
  // Words[3] = "Type" (from the outer "SomeType") and the identifier
  // resolves to "OtherType".
  auto result = metadataReader.demangle(
      RemoteRef<char>(RemoteAddress(mangledNameAddr, 0),
                      reinterpret_cast<const char *>(mangledName)),
      MangledNameKind::Type, dem);

  ASSERT_NE(result, nullptr);

  // Result: SomeModule.SomeType<OtherModule.OtherType.OtherType>
  // Tree: Type → BoundGenericStructure → [Type(Structure), TypeList]
  ASSERT_EQ(result->getKind(), Node::Kind::Type);
  auto boundGeneric = result->getChild(0);
  ASSERT_EQ(boundGeneric->getKind(), Node::Kind::BoundGenericStructure);

  // First child: the generic type SomeModule.SomeType
  auto someType = boundGeneric->getChild(0);
  ASSERT_EQ(someType->getKind(), Node::Kind::Type);
  auto structure = someType->getChild(0);
  ASSERT_EQ(structure->getKind(), Node::Kind::Structure);
  auto module = structure->getChild(0);
  ASSERT_EQ(module->getKind(), Node::Kind::Module);
  EXPECT_EQ(module->getText(), "SomeModule");
  auto ident = structure->getChild(1);
  ASSERT_EQ(ident->getKind(), Node::Kind::Identifier);
  EXPECT_EQ(ident->getText(), "SomeType");

  // Second child: the type argument list containing the generic argument.
  // The word substitution 'D' = Words[3] = "Type" must resolve correctly
  // for this identifier to be "OtherType".
  auto typeList = boundGeneric->getChild(1);
  ASSERT_EQ(typeList->getKind(), Node::Kind::TypeList);
  auto argType = typeList->getChild(0);
  ASSERT_EQ(argType->getKind(), Node::Kind::Type);
  auto argStruct = argType->getChild(0);
  ASSERT_EQ(argStruct->getKind(), Node::Kind::Structure);
  auto argIdent = argStruct->getChild(1);
  ASSERT_EQ(argIdent->getKind(), Node::Kind::Identifier);
  EXPECT_EQ(argIdent->getText(), "OtherType");
}

// A class descriptor in the inspected process can name itself as its own
// resilient superclass. Walking that chain must stop rather than recurse until
// the stack runs out.
TEST(MetadataReader, ResilientSuperclassCycleTerminates) {
  // The bytes below are laid out by hand, so make sure the descriptor is still
  // the shape they assume.
  static_assert(sizeof(TargetClassDescriptor<Runtime>) == 44,
                "class descriptor layout changed");

  struct ClassDescriptorBytes {
    uint32_t Flags;
    int32_t Parent;
    int32_t Name;
    int32_t AccessFunctionPtr;
    int32_t Fields;
    int32_t SuperclassType;
    uint32_t ResilientMetadataBounds;
    uint32_t ExtraClassFlags;
    uint32_t NumImmediateMembers;
    uint32_t NumFields;
    uint32_t FieldOffsetVectorOffset;
    int32_t ResilientSuperclass;
  };
  static_assert(offsetof(ClassDescriptorBytes, ResilientSuperclass) ==
                    sizeof(TargetClassDescriptor<Runtime>),
                "resilient superclass is not the first trailing object");

  TypeContextDescriptorFlags typeFlags;
  typeFlags.class_setHasResilientSuperclass(true);
  typeFlags.class_setResilientSuperclassReferenceKind(
      TypeReferenceKind::DirectTypeDescriptor);
  ContextDescriptorFlags flags(ContextDescriptorKind::Class,
                               /*isGeneric*/ false, /*isUnique*/ true,
                               /*hasInvertibleProtocols*/ false,
                               typeFlags.getOpaqueValue());

  ClassDescriptorBytes descriptor = {};
  descriptor.Flags = flags.getIntValue();
  // Relative pointer back to the start of the descriptor itself.
  descriptor.ResilientSuperclass =
      -int32_t(offsetof(ClassDescriptorBytes, ResilientSuperclass));

  const uint64_t descriptorAddr = 0x1000;
  auto reader = std::make_shared<MockMemoryReader>();
  reader->addMemory(descriptorAddr, &descriptor, sizeof(descriptor));

  TestMetadataReader metadataReader(reader);
  auto descriptorRef =
      metadataReader.readContextDescriptor(RemoteAddress(descriptorAddr, 0));
  ASSERT_TRUE(descriptorRef);

  EXPECT_FALSE(metadataReader.getClassMetadataBounds(descriptorRef).has_value());
}

// Test that reading a mangled name fails when the accumulated name grows past
// the reader's size limit. A mangled name is read in NUL-terminated chunks,
// because a symbolic reference can contain a NUL byte. Memory tiled with the
// five-byte pattern 01 41 41 41 00 puts every terminator inside a symbolic
// reference payload, so the reader always wants one more chunk.
TEST(MetadataReader, MangledNameAccumulationIsBounded) {
  auto reader = std::make_shared<MockMemoryReader>();

  const uint64_t moduleAddr = 0x1000;
  const uint64_t moduleNameAddr = 0x1100;
  const uint64_t extensionAddr = 0x2000;
  const uint64_t mangledNameAddr = 0x3000;

  uint32_t moduleDescriptor[] = {
      ContextDescriptorFlags(ContextDescriptorKind::Module, /*isGeneric*/ false,
                             /*isUnique*/ true,
                             /*hasInvertibleProtocols*/ false,
                             /*kindSpecificFlags*/ 0)
          .getIntValue(),
      0, uint32_t(int32_t(moduleNameAddr - (moduleAddr + 8)))};
  reader->addMemory(moduleAddr, moduleDescriptor, sizeof(moduleDescriptor));
  reader->addMemory(moduleNameAddr, "M", 2);

  uint32_t extensionDescriptor[] = {
      ContextDescriptorFlags(ContextDescriptorKind::Extension,
                             /*isGeneric*/ false, /*isUnique*/ true,
                             /*hasInvertibleProtocols*/ false,
                             /*kindSpecificFlags*/ 0)
          .getIntValue(),
      uint32_t(int32_t(moduleAddr - (extensionAddr + 4))),
      uint32_t(int32_t(mangledNameAddr - (extensionAddr + 8)))};
  reader->addMemory(extensionAddr, extensionDescriptor,
                    sizeof(extensionDescriptor));

  const uint8_t pattern[] = {0x01, 'A', 'A', 'A', 0x00};
  std::vector<uint8_t> mangledName(8 * 1024 * 1024);
  for (size_t i = 0; i + sizeof(pattern) <= mangledName.size();
       i += sizeof(pattern))
    memcpy(mangledName.data() + i, pattern, sizeof(pattern));
  reader->addMemory(mangledNameAddr, mangledName.data(), mangledName.size());

  TestMetadataReader metadataReader(reader);
  Demangler dem;
  auto result = metadataReader.readDemanglingForContextDescriptor(
      RemoteAddress(extensionAddr, 0), dem);

  EXPECT_EQ(result, nullptr);
  EXPECT_GT(reader->getStringBytesRead(), uint64_t(512 * 1024));
  EXPECT_LT(reader->getStringBytesRead(), uint64_t(2 * 1024 * 1024));
}

namespace {
/// Exposes the protected metadata reading entry points.
struct MetadataReadingTestReader : TestMetadataReader {
  using TestMetadataReader::TestMetadataReader;
  using TestMetadataReader::readMetadata;
  using TestMetadataReader::readMetadataAndSize;
};
} // end anonymous namespace

// Test that existential metadata whose protocol count runs past the reader's
// size limit fails to read.
TEST(MetadataReader, OversizedExistentialMetadataFailsToRead) {
  struct ExistentialMetadataBytes {
    uint64_t Kind;
    uint32_t Flags;
    uint32_t NumProtocols;
  };
  static_assert(sizeof(ExistentialMetadataBytes) ==
                    sizeof(TargetExistentialTypeMetadata<Runtime>),
                "existential metadata layout changed");

  ExistentialMetadataBytes metadata = {};
  metadata.Kind = uint64_t(MetadataKind::Existential);
  metadata.NumProtocols = 0x100000;

  const uint64_t metadataAddr = 0x1000;
  auto reader = std::make_shared<MockMemoryReader>();
  reader->addMemory(metadataAddr, &metadata, sizeof(metadata));

  MetadataReadingTestReader metadataReader(reader);
  auto result =
      metadataReader.readMetadataAndSize(RemoteAddress(metadataAddr, 0));
  EXPECT_FALSE(result.first);
  EXPECT_EQ(result.second, 0u);
  EXPECT_FALSE(metadataReader.readMetadata(RemoteAddress(metadataAddr, 0)));
}

// Test that existential metadata whose protocol list can't be read fails to
// read.
TEST(MetadataReader, TruncatedExistentialMetadataFailsToRead) {
  struct ExistentialMetadataBytes {
    uint64_t Kind;
    uint32_t Flags;
    uint32_t NumProtocols;
  };

  ExistentialMetadataBytes metadata = {};
  metadata.Kind = uint64_t(MetadataKind::Existential);
  metadata.NumProtocols = 4;

  const uint64_t metadataAddr = 0x1000;
  auto reader = std::make_shared<MockMemoryReader>();
  reader->addMemory(metadataAddr, &metadata, sizeof(metadata));

  MetadataReadingTestReader metadataReader(reader);
  auto result =
      metadataReader.readMetadataAndSize(RemoteAddress(metadataAddr, 0));
  EXPECT_FALSE(result.first);
  EXPECT_EQ(result.second, 0u);
  EXPECT_FALSE(metadataReader.readMetadata(RemoteAddress(metadataAddr, 0)));
}

// Test that, without Objective-C interop, the stored properties of a class
// start at the instance size of its immediate superclass.
TEST(MetadataReader, InstanceStartOfClassWithSuperclassChain) {
  struct ClassMetadataBytes {
    uint64_t Kind;
    uint64_t Superclass;
    uint32_t Flags;
    uint32_t InstanceAddressPoint;
    uint32_t InstanceSize;
    uint16_t InstanceAlignMask;
    uint16_t Reserved;
    uint32_t ClassSize;
    uint32_t ClassAddressPoint;
    uint64_t Description;
    uint64_t IVarDestroyer;
  };
  static_assert(sizeof(ClassMetadataBytes) ==
                    sizeof(TargetClassMetadataType<Runtime>),
                "class metadata layout changed");

  // The isa pointer and the reference counts take 16 bytes.
  // class Base { var a: Int }        // instance size 24
  // class Middle: Base { var b: Int } // instance size 32
  // class Leaf: Middle { var c: Int } // instance size 40
  const uint64_t baseAddr = 0x1000;
  const uint64_t middleAddr = 0x2000;
  const uint64_t leafAddr = 0x3000;

  ClassMetadataBytes base = {};
  base.Kind = uint64_t(MetadataKind::Class);
  base.InstanceSize = 24;

  ClassMetadataBytes middle = {};
  middle.Kind = uint64_t(MetadataKind::Class);
  middle.Superclass = baseAddr;
  middle.InstanceSize = 32;

  ClassMetadataBytes leaf = {};
  leaf.Kind = uint64_t(MetadataKind::Class);
  leaf.Superclass = middleAddr;
  leaf.InstanceSize = 40;

  auto reader = std::make_shared<MockMemoryReader>();
  reader->addMemory(baseAddr, &base, sizeof(base));
  reader->addMemory(middleAddr, &middle, sizeof(middle));
  reader->addMemory(leafAddr, &leaf, sizeof(leaf));

  TestMetadataReader metadataReader(reader);
  EXPECT_EQ(metadataReader.readInstanceStartFromClassMetadata(
                RemoteAddress(baseAddr, 0)),
            16u);
  EXPECT_EQ(metadataReader.readInstanceStartFromClassMetadata(
                RemoteAddress(middleAddr, 0)),
            24u);
  EXPECT_EQ(metadataReader.readInstanceStartFromClassMetadata(
                RemoteAddress(leafAddr, 0)),
            32u);
}

// Test that a context descriptor whose trailing objects run past the reader's
// size limit fails to read.
TEST(MetadataReader, OversizedContextDescriptorFailsToRead) {
  struct ProtocolDescriptorBytes {
    uint32_t Flags;
    int32_t Parent;
    int32_t Name;
    uint32_t NumRequirementsInSignature;
    uint32_t NumRequirements;
    int32_t AssociatedTypeNames;
  };
  static_assert(sizeof(ProtocolDescriptorBytes) ==
                    sizeof(TargetProtocolDescriptor<Runtime>),
                "protocol descriptor layout changed");

  ProtocolDescriptorBytes descriptor = {};
  descriptor.Flags =
      ContextDescriptorFlags(ContextDescriptorKind::Protocol,
                             /*isGeneric*/ false, /*isUnique*/ true,
                             /*hasInvertibleProtocols*/ false,
                             /*kindSpecificFlags*/ 0)
          .getIntValue();
  descriptor.NumRequirements = 0x100000;

  const uint64_t descriptorAddr = 0x1000;
  auto reader = std::make_shared<MockMemoryReader>();
  reader->addMemory(descriptorAddr, &descriptor, sizeof(descriptor));

  TestMetadataReader metadataReader(reader);
  EXPECT_FALSE(
      metadataReader.readContextDescriptor(RemoteAddress(descriptorAddr, 0)));
}
