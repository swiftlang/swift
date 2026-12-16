//===--- ObjectFileContextTest.cpp ----------------------------------------===//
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

#include "swift/StaticMirror/ObjectFileContext.h"
#include "swift/Remote/RemoteAddress.h"
#include "llvm/ADT/SmallVector.h"
#include "llvm/ADT/StringExtras.h"
#include "llvm/BinaryFormat/ELF.h"
#include "llvm/Object/ObjectFile.h"
#include "llvm/ObjectYAML/yaml2obj.h"
#include "llvm/Support/Format.h"
#include "llvm/Support/LEB128.h"
#include "llvm/Support/raw_ostream.h"
#include "gtest/gtest.h"

using namespace swift;
using namespace swift::static_mirror;

namespace {

// Minimal ELF64 dynamic library that exposes the two relocations
// Image::scanELFType records:
//   * R_X86_64_RELATIVE — pure-address branch (no symbol name). The recorded
//     value is `HeaderAddress + r_addend`, so a non-zero addend lets us
//     verify the addend was actually folded into the recorded address.
//   * R_X86_64_64       — symbol-named branch (resolved via the LLVM resolver).
//
// Also exposing the `image_local` symbol to verify `getSymbolAddress`.
// `PT_LOAD` covers all sections so `reloc` offsets fall inside a segment
// that `decodeImageIndexAndAddress` can find.
constexpr llvm::StringLiteral kFixtureYaml = R"(--- !ELF
FileHeader:
  Class:   ELFCLASS64
  Data:    ELFDATA2LSB
  Type:    ET_DYN
  Machine: EM_X86_64
Sections:
  - Name:    .text
    Type:    SHT_PROGBITS
    Flags:   [ SHF_ALLOC, SHF_EXECINSTR ]
    Address: 0x1000
    Size:    0x10
  - Name:    .data
    Type:    SHT_PROGBITS
    Flags:   [ SHF_ALLOC, SHF_WRITE ]
    Address: 0x1010
    Size:    0x20
  - Name:    .rela.dyn
    Type:    SHT_RELA
    Flags:   [ SHF_ALLOC ]
    Address: 0x1030
    Link:    .dynsym
    Relocations:
      - Offset: 0x1010
        Type:   R_X86_64_RELATIVE
        Addend: 0x0004
      - Offset: 0x1018
        Type:   R_X86_64_64
        Symbol: external
  - Name:    .dynamic
    Type:    SHT_DYNAMIC
    Flags:   [ SHF_ALLOC ]
    Address: 0x1080
    Link:    .dynstr
    Entries:
      - Tag:   DT_RELA
        Value: 0x1030
      - Tag:   DT_RELASZ
        Value: 0x30
      - Tag:   DT_RELAENT
        Value: 0x18
      - Tag:   DT_NULL
        Value: 0x0
Symbols:
  - Name:    image_local
    Type:    STT_FUNC
    Section: .text
    Value:   0x1000
    Binding: STB_GLOBAL
DynamicSymbols:
  - Name:    external
ProgramHeaders:
  - Type:     PT_LOAD
    Flags:    [ PF_R ]
    VAddr:    0x1000
    FirstSec: .text
    LastSec:  .dynamic
)";

std::unique_ptr<llvm::object::ObjectFile>
buildFixture(llvm::SmallVectorImpl<char> &Storage) {
  return llvm::yaml::yaml2ObjectFile(
      Storage, kFixtureYaml,
      [](const llvm::Twine &Msg) { ADD_FAILURE() << Msg.str(); });
}

class ObjectFileContextTest : public ::testing::Test {
protected:
  llvm::SmallVector<char, 0> Storage0;
  llvm::SmallVector<char, 0> Storage1;
  std::unique_ptr<llvm::object::ObjectFile> Obj0;
  std::unique_ptr<llvm::object::ObjectFile> Obj1;

  void SetUp() override {
    Obj0 = buildFixture(Storage0);
    Obj1 = buildFixture(Storage1);
    ASSERT_TRUE(Obj0);
    ASSERT_TRUE(Obj1);
  }
};

// A two-image setup is required to make the slide non-zero — with a single
// image, ObjectMemoryReader leaves Slide at 0 and the asymmetry fix becomes a
// no-op that the test couldn't observe.
TEST_F(ObjectFileContextTest, SymmetricPointerReaders) {
  std::vector<const llvm::object::ObjectFile *> Objects{Obj0.get(), Obj1.get()};
  ObjectMemoryReader Reader(Objects);

  constexpr uint64_t HeaderAddress = 0x1000;
  constexpr uint64_t LocalSymbolValue = 0x1000;
  constexpr uint64_t RelativeRelocOffset = 0x1010;
  constexpr uint64_t RelativeRelocAddend = 0x0004;
  constexpr uint64_t SymbolNamedRelocOffset = 0x1018;

  auto Image1Start = Reader.getImageStartAddress(1);
  uint64_t Slide1 = Image1Start.getRawAddress() - HeaderAddress;
  ASSERT_NE(Slide1, 0u)
      << "Multi-image setup should produce a non-zero slide for image 1";

  /// Verify resolved symbol address includes image1 slide.
  {
    auto Resolved = Reader.getSymbolAddress(Image1Start, "image_local");
    EXPECT_EQ(Resolved.getRawAddress(), LocalSymbolValue + Slide1);
  }

  // Verify looking up a dynamic symbol by relocation address works and that it
  // includes the addend and image slide.
  {
    swift::remote::RemoteAddress RelocAddr(
        RelativeRelocOffset + Slide1,
        swift::remote::RemoteAddress::DefaultAddressSpace);
    auto Resolved = Reader.getDynamicSymbol(RelocAddr);
    ASSERT_TRUE(static_cast<bool>(Resolved));
    EXPECT_TRUE(Resolved.getSymbol().empty());
    EXPECT_EQ(Resolved.getResolvedAddress().getRawAddress(),
              HeaderAddress + RelativeRelocAddend + Slide1);
  }

  // Verify that looking up a symbol by name preserves the symbol name and
  // resolve address is empty.
  {
    swift::remote::RemoteAddress RelocAddr(
        SymbolNamedRelocOffset + Slide1,
        swift::remote::RemoteAddress::DefaultAddressSpace);
    auto Resolved = Reader.getDynamicSymbol(RelocAddr);
    ASSERT_TRUE(static_cast<bool>(Resolved));
    EXPECT_EQ(Resolved.getSymbol(), "external");
    EXPECT_FALSE(static_cast<bool>(Resolved.getResolvedAddress()));
  }
}

// A relocation section format on one architecture, along with the relocation
// types that `Image::scanELFType` handles differently.
struct ELFRelocationFormat {
  const char *Name;
  bool Is64;
  const char *Machine;
  unsigned SectionType;
  uint32_t Relative;
  uint32_t Absolute;
  uint32_t GlobDat;
  /// Whether GLOB_DAT relocations resolve to S + A rather than S.
  bool GlobDatHasAddend;

  bool isRela() const {
    return SectionType == llvm::ELF::SHT_RELA ||
           SectionType == llvm::ELF::SHT_ANDROID_RELA;
  }
  bool isPacked() const {
    return SectionType == llvm::ELF::SHT_ANDROID_REL ||
           SectionType == llvm::ELF::SHT_ANDROID_RELA;
  }
  unsigned wordSize() const { return Is64 ? 8 : 4; }

  friend void PrintTo(const ELFRelocationFormat &Format, std::ostream *OS) {
    *OS << Format.Name;
  }
};

// The fixture applies one relocation of each type to consecutive words of
// .data. Each has a distinct non-zero addend, except NONE, which has no
// symbol. The image starts at address 0, like shared libraries do, so a
// RELATIVE relocation resolves to its addend.
constexpr uint64_t DataAddress = 0x1000;
constexpr uint64_t RelativeAddend = 0x1008;
constexpr int64_t AbsoluteAddend = 0x8;
constexpr int64_t GlobDatAddend = 0x10;
// The value of the GLOB_DAT and NONE words, which mustn't show up in results.
constexpr uint64_t IgnoredWord = 0x40;
constexpr uint64_t RelocationSectionAddress = 0x1100;
// R_*_NONE is 0 on every architecture.
constexpr uint32_t NoneType = 0;

struct FixtureRelocation {
  uint64_t Offset;
  uint32_t Type;
  /// Index into .dynsym, or 0 for none.
  uint32_t Symbol;
  int64_t Addend;
};

// Encodes `Relocs` in Android's packed relocation format, as one group in
// which every relocation lists all of its fields.
std::string encodeAndroidPacked(const ELFRelocationFormat &Format,
                                llvm::ArrayRef<FixtureRelocation> Relocs) {
  std::string Bytes = "APS2";
  llvm::raw_string_ostream OS(Bytes);
  llvm::encodeSLEB128(Relocs.size(), OS);
  llvm::encodeSLEB128(/*initial offset=*/0, OS);
  llvm::encodeSLEB128(Relocs.size(), OS);
  llvm::encodeSLEB128(
      Format.isRela() ? llvm::ELF::RELOCATION_GROUP_HAS_ADDEND_FLAG : 0, OS);
  uint64_t Offset = 0;
  int64_t Addend = 0;
  for (const FixtureRelocation &R : Relocs) {
    llvm::encodeSLEB128(R.Offset - Offset, OS);
    Offset = R.Offset;
    uint64_t Info = Format.Is64 ? (uint64_t(R.Symbol) << 32) | R.Type
                                : (R.Symbol << 8) | R.Type;
    llvm::encodeSLEB128(Info, OS);
    if (Format.isRela()) {
      llvm::encodeSLEB128(R.Addend - Addend, OS);
      Addend = R.Addend;
    }
  }
  return llvm::toHex(OS.str());
}

std::string buildRelocationFixtureYaml(const ELFRelocationFormat &Format) {
  unsigned WordSize = Format.wordSize();
  const FixtureRelocation Relocs[] = {
      {DataAddress, Format.Relative, 0, RelativeAddend},
      {DataAddress + WordSize, Format.Absolute, 1, AbsoluteAddend},
      {DataAddress + 2 * WordSize, Format.GlobDat, 1, GlobDatAddend},
      {DataAddress + 3 * WordSize, NoneType, 0, 0},
  };

  // The relocated words hold the addends, which is where REL relocations keep
  // them. lld's --apply-dynamic-relocs writes them for RELA relocations too.
  // Dynamic loaders ignore the word for GLOB_DAT relocations, and NONE
  // relocations do nothing.
  std::string Data;
  for (uint64_t Value :
       {RelativeAddend, uint64_t(AbsoluteAddend), IgnoredWord, IgnoredWord})
    for (unsigned I = 0; I != WordSize; ++I)
      Data.push_back(char(Value >> (8 * I)));

  std::string Yaml;
  llvm::raw_string_ostream OS(Yaml);
  OS << "--- !ELF\n"
     << "FileHeader:\n"
     << "  Class:   " << (Format.Is64 ? "ELFCLASS64" : "ELFCLASS32") << "\n"
     << "  Data:    ELFDATA2LSB\n"
     << "  Type:    ET_DYN\n"
     << "  Machine: " << Format.Machine << "\n"
     << "Sections:\n"
     << "  - Name:    .data\n"
     << "    Type:    SHT_PROGBITS\n"
     << "    Flags:   [ SHF_ALLOC, SHF_WRITE ]\n"
     << "    Address: " << llvm::format_hex(DataAddress, 6) << "\n"
     << "    Offset:  " << llvm::format_hex(DataAddress, 6) << "\n"
     << "    Content: " << llvm::toHex(Data) << "\n"
     << "  - Name:    " << (Format.isRela() ? ".rela.dyn" : ".rel.dyn") << "\n"
     << "    Type:    " << llvm::format_hex(Format.SectionType, 10) << "\n"
     << "    Flags:   [ SHF_ALLOC ]\n"
     << "    Address: " << llvm::format_hex(RelocationSectionAddress, 6) << "\n"
     << "    Link:    .dynsym\n";
  if (Format.isPacked()) {
    OS << "    Content: " << encodeAndroidPacked(Format, Relocs) << "\n";
  } else {
    OS << "    Relocations:\n";
    for (const FixtureRelocation &R : Relocs) {
      OS << "      - Offset: " << llvm::format_hex(R.Offset, 6) << "\n"
         << "        Type:   " << llvm::format_hex(R.Type, 6) << "\n";
      if (R.Symbol)
        OS << "        Symbol: external\n";
      if (Format.isRela())
        OS << "        Addend: " << R.Addend << "\n";
    }
    // `dynamic_relocation_sections` finds REL and RELA sections through the
    // dynamic table.
    OS << "  - Name:    .dynamic\n"
       << "    Type:    SHT_DYNAMIC\n"
       << "    Flags:   [ SHF_ALLOC ]\n"
       << "    Address: 0x1200\n"
       << "    Link:    .dynstr\n"
       << "    Entries:\n"
       << "      - Tag:   " << (Format.isRela() ? "DT_RELA" : "DT_REL") << "\n"
       << "        Value: " << llvm::format_hex(RelocationSectionAddress, 6)
       << "\n"
       << "      - Tag:   DT_NULL\n"
       << "        Value: 0x0\n";
  }
  OS << "DynamicSymbols:\n"
     << "  - Name:    external\n"
     << "ProgramHeaders:\n"
     << "  - Type:     PT_LOAD\n"
     << "    Flags:    [ PF_R, PF_W ]\n"
     << "    VAddr:    0x0\n"
     << "    Offset:   0x0\n"
     << "    FirstSec: .data\n"
     << "    LastSec:  .data\n";
  return OS.str();
}

class ELFDynamicRelocationTest
    : public ::testing::TestWithParam<ELFRelocationFormat> {};

TEST_P(ELFDynamicRelocationTest, ReadPointers) {
  const ELFRelocationFormat &Format = GetParam();
  llvm::SmallVector<char, 0> Storage;
  std::unique_ptr<llvm::object::ObjectFile> Obj = llvm::yaml::yaml2ObjectFile(
      Storage, buildRelocationFixtureYaml(Format),
      [](const llvm::Twine &Msg) { ADD_FAILURE() << Msg.str(); });
  ASSERT_TRUE(Obj);
  std::vector<const llvm::object::ObjectFile *> Objects{Obj.get()};
  ObjectMemoryReader Reader(Objects);

  unsigned WordSize = Format.wordSize();
  auto wordAddress = [&](unsigned Index) {
    return swift::remote::RemoteAddress(
        DataAddress + Index * WordSize,
        swift::remote::RemoteAddress::DefaultAddressSpace);
  };

  {
    SCOPED_TRACE("RELATIVE");
    auto Pointer = Reader.readPointer(wordAddress(0), WordSize);
    ASSERT_TRUE(Pointer);
    EXPECT_TRUE(Pointer->getSymbol().empty());
    EXPECT_EQ(Pointer->getResolvedAddress().getRawAddress(), RelativeAddend);
  }
  {
    SCOPED_TRACE("absolute");
    auto Pointer = Reader.readPointer(wordAddress(1), WordSize);
    ASSERT_TRUE(Pointer);
    EXPECT_EQ(Pointer->getSymbol(), "external");
    EXPECT_EQ(Pointer->getOffset(), AbsoluteAddend);
  }
  {
    SCOPED_TRACE("GLOB_DAT");
    auto Pointer = Reader.readPointer(wordAddress(2), WordSize);
    ASSERT_TRUE(Pointer);
    EXPECT_EQ(Pointer->getSymbol(), "external");
    int64_t ExpectedOffset =
        Format.isRela() && Format.GlobDatHasAddend ? GlobDatAddend : 0;
    EXPECT_EQ(Pointer->getOffset(), ExpectedOffset);
  }
  {
    SCOPED_TRACE("NONE");
    EXPECT_FALSE(static_cast<bool>(Reader.getDynamicSymbol(wordAddress(3))));
  }
}

std::vector<ELFRelocationFormat> relocationFormats() {
  using namespace llvm::ELF;
  return {
      {"x86_64_RELA", true, "EM_X86_64", SHT_RELA, R_X86_64_RELATIVE,
       R_X86_64_64, R_X86_64_GLOB_DAT, false},
      {"x86_64_ANDROID_RELA", true, "EM_X86_64", SHT_ANDROID_RELA,
       R_X86_64_RELATIVE, R_X86_64_64, R_X86_64_GLOB_DAT, false},
      {"AArch64_RELA", true, "EM_AARCH64", SHT_RELA, R_AARCH64_RELATIVE,
       R_AARCH64_ABS64, R_AARCH64_GLOB_DAT, true},
      {"AArch64_ANDROID_RELA", true, "EM_AARCH64", SHT_ANDROID_RELA,
       R_AARCH64_RELATIVE, R_AARCH64_ABS64, R_AARCH64_GLOB_DAT, true},
      {"i386_REL", false, "EM_386", SHT_REL, R_386_RELATIVE, R_386_32,
       R_386_GLOB_DAT, false},
      {"i386_ANDROID_REL", false, "EM_386", SHT_ANDROID_REL, R_386_RELATIVE,
       R_386_32, R_386_GLOB_DAT, false},
      {"ARM_REL", false, "EM_ARM", SHT_REL, R_ARM_RELATIVE, R_ARM_ABS32,
       R_ARM_GLOB_DAT, false},
      {"ARM_ANDROID_REL", false, "EM_ARM", SHT_ANDROID_REL, R_ARM_RELATIVE,
       R_ARM_ABS32, R_ARM_GLOB_DAT, false},
  };
}

INSTANTIATE_TEST_SUITE_P(
    ObjectFileContextTest, ELFDynamicRelocationTest,
    ::testing::ValuesIn(relocationFormats()),
    [](const ::testing::TestParamInfo<ELFRelocationFormat> &Info) {
      return std::string(Info.param.Name);
    });

} // namespace
