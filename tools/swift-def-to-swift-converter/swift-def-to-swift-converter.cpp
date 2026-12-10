//===--- swift-def-to-swift-converter.cpp ---------------------------------===//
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
//
// Generates Swift bindings for the diagnostics declared in one of the
// compiler's Diagnostics*.def files, so that Swift code in the compiler (notably
// ASTGen) can emit them. Diagnostic IDs are unique across the .def files, since
// they are all one enum, so the bindings generated from different files cannot
// collide.
//
// Each diagnostic becomes a static member of `CompilerDiagnostic`, named by
// the diagnostic's ID converted to lowerCamelCase, whose parameters mirror the
// diagnostic's signature. The signature is expanded into the function type
// `void Signature`, as `swift::diag` declares the diagnostic for C++, so the
// parameter types come from the C++ type system. A diagnostic whose signature
// mentions a type that Swift code cannot pass is listed in a comment at the
// end of the generated file instead.
//
//===----------------------------------------------------------------------===//

#include "swift/AST/DiagnosticsCommon.h"
#include "swift/AST/DiagnosticsParse.h"
#include "swift/AST/DiagnosticsSema.h"
#include "swift/Basic/LLVMInitialize.h"
#include "llvm/ADT/STLExtras.h"
#include "llvm/ADT/SmallVector.h"
#include "llvm/ADT/StringExtras.h"
#include "llvm/ADT/StringMap.h"
#include "llvm/ADT/StringRef.h"
#include "llvm/Support/CommandLine.h"
#include "llvm/Support/FileSystem.h"
#include "llvm/Support/MemoryBuffer.h"
#include "llvm/Support/Path.h"
#include "llvm/Support/raw_ostream.h"
#include <cstdlib>
#include <optional>
#include <string>
#include <utility>
#include <vector>

namespace {

/// How Swift code passes an argument of the C++ diagnostic argument type
/// \c T: the type of the Swift parameter, and the case of
/// \c CompilerDiagnosticArgument that wraps it. Swift code cannot pass a type
/// without a specialization.
template <typename T>
struct SwiftArgument {
  static constexpr bool isSupported = false;
};

// A specialization is unused while no diagnostic in the .def file takes its
// type.
#define SWIFT_ARGUMENT(CXX_TYPE, SWIFT_TYPE, CASE)                             \
  template <>                                                                  \
  struct SwiftArgument<CXX_TYPE> {                                             \
    [[maybe_unused]] static constexpr bool isSupported = true;                 \
    [[maybe_unused]] static constexpr const char *type = SWIFT_TYPE;           \
    [[maybe_unused]] static constexpr const char *argumentCase = CASE;         \
  };
SWIFT_ARGUMENT(llvm::StringRef, "String", "string")
SWIFT_ARGUMENT(swift::Identifier, "Identifier", "identifier")
SWIFT_ARGUMENT(bool, "Bool", "boolean")
SWIFT_ARGUMENT(unsigned, "UInt", "unsigned")
SWIFT_ARGUMENT(int, "Int", "integer")
SWIFT_ARGUMENT(swift::StaticSpellingKind, "BridgedStaticSpelling", "staticSpelling")
SWIFT_ARGUMENT(const swift::DeclAttribute *, "BridgedDeclAttribute", "declAttribute")
#undef SWIFT_ARGUMENT

/// Swift keywords that cannot be used as a member name without backticks.
const llvm::StringRef swiftKeywords[] = {
    // Declarations
    "associatedtype", "class", "deinit", "enum", "extension", "fileprivate",
    "func", "import", "init", "inout", "internal", "let", "open", "operator",
    "private", "precedencegroup", "protocol", "public", "rethrows", "static",
    "struct", "subscript", "typealias", "var",
    // Statements
    "break", "case", "catch", "continue", "default", "defer", "do", "else",
    "fallthrough", "for", "guard", "if", "in", "repeat", "return", "throw",
    "switch", "where", "while",
    // Expressions and types
    "Any", "as", "await", "false", "is", "nil", "self", "Self", "super",
    "throws", "true", "try"};

/// Turns a \c lower_snake_case diagnostic ID into the \c lowerCamelCase name
/// of its Swift member, escaped if it is a Swift keyword.
std::string swiftify(llvm::StringRef id) {
  std::string name;
  bool uppercaseNext = false;
  for (char c : id) {
    if (c == '_') {
      uppercaseNext = true;
      continue;
    }
    name.push_back(uppercaseNext ? llvm::toUpper(c) : c);
    uppercaseNext = false;
  }
  if (llvm::is_contained(swiftKeywords, name))
    return "`" + name + "`";
  return name;
}

/// Collects the Swift bindings of diagnostics.
class BindingsWriter {
  std::string members;
  llvm::raw_string_ostream os{members};

  /// The diagnostics that Swift code cannot emit, with the spellings of their
  /// signatures.
  std::vector<std::pair<llvm::StringRef, llvm::StringRef>> skipped;

  /// The diagnostic ID that each Swift member name was generated from.
  llvm::StringMap<llvm::StringRef> idsByMember;

  bool hadError = false;

  template <typename Signature>
  struct SignatureWriter;

public:
  /// Adds the diagnostic \p id whose arguments are the parameters of the
  /// function type \p Signature. \p kind is its kind as spelled in the .def
  /// file, \p text its message, and \p signatureSpelling the spelling of its
  /// signature.
  template <typename Signature>
  void add(llvm::StringRef id, llvm::StringRef kind, llvm::StringRef text,
           llvm::StringRef signatureSpelling) {
    SignatureWriter<Signature>::write(*this, id, kind, text, signatureSpelling);
  }

  /// Returns the contents of the Swift file, or \c std::nullopt after
  /// reporting an error.
  std::optional<std::string> finish(llvm::StringRef defName,
                                    llvm::StringRef generatorName);

private:
  /// Starts the Swift member for \p id and returns its name.
  std::optional<std::string>
  beginMember(llvm::StringRef id, llvm::StringRef kind, llvm::StringRef text);

  void writeDocComment(llvm::StringRef kind, llvm::StringRef text);
};

template <typename... Args>
struct BindingsWriter::SignatureWriter<void(Args...)> {
  static void write(BindingsWriter &writer, llvm::StringRef id,
                    llvm::StringRef kind, llvm::StringRef text,
                    llvm::StringRef signatureSpelling) {
    if constexpr (!(SwiftArgument<Args>::isSupported && ...)) {
      writer.skipped.emplace_back(id, signatureSpelling);
    } else {
      auto member = writer.beginMember(id, kind, text);
      if (!member)
        return;
      if constexpr (sizeof...(Args) == 0) {
        writer.os << "  static var " << *member << ": Self {\n"
                  << "    Self(." << id << ")\n"
                  << "  }\n";
      } else {
        writeFunction(writer.os, *member, id,
                      std::index_sequence_for<Args...>());
      }
    }
  }

  template <size_t... Indices>
  static void writeFunction(llvm::raw_ostream &os, llvm::StringRef member,
                            llvm::StringRef id,
                            std::index_sequence<Indices...>) {
    os << "  static func " << member << "(";
    ((os << (Indices == 0 ? "" : ", ") << "_ a" << Indices << ": "
         << SwiftArgument<Args>::type),
     ...);
    os << ") -> Self {\n"
       << "    Self(." << id << ", [";
    ((os << (Indices == 0 ? "" : ", ") << '.'
         << SwiftArgument<Args>::argumentCase << "(a" << Indices << ')'),
     ...);
    os << "])\n"
       << "  }\n";
  }
};

std::optional<std::string> BindingsWriter::beginMember(llvm::StringRef id,
                                                       llvm::StringRef kind,
                                                       llvm::StringRef text) {
  std::string member = swiftify(id);
  auto inserted = idsByMember.insert({member, id});
  if (!inserted.second) {
    llvm::errs() << "error: diagnostics " << inserted.first->second << " and "
                 << id << " both map to the Swift member " << member << "\n";
    hadError = true;
    return std::nullopt;
  }

  os << "\n";
  writeDocComment(kind, text);
  os << "  ///\n"
     << "  /// C++: `diag::" << id << "`\n";
  return member;
}

/// Writes the kind and text of a diagnostic as a doc comment, with the
/// whitespace of the text collapsed, wrapped at 76 columns.
void BindingsWriter::writeDocComment(llvm::StringRef kind,
                                     llvm::StringRef text) {
  llvm::SmallVector<llvm::StringRef, 16> textWords;
  llvm::SplitString(text, textWords);
  std::string comment = (kind.lower() + ": " + llvm::join(textWords, " "));

  llvm::SmallVector<llvm::StringRef, 16> words;
  llvm::StringRef(comment).split(words, ' ', /*MaxSplit=*/-1,
                                 /*KeepEmpty=*/true);

  const size_t width = 76;
  std::string line = "///";
  for (llvm::StringRef word : words) {
    if (line.size() + 1 + word.size() > width && line != "///") {
      os << "  " << line << "\n";
      line = "///  ";
    }
    line += " ";
    line += word;
  }
  os << "  " << line << "\n";
}

std::optional<std::string>
BindingsWriter::finish(llvm::StringRef defName, llvm::StringRef generatorName) {
  if (hadError)
    return std::nullopt;

  std::string contents;
  llvm::raw_string_ostream out(contents);
  llvm::StringRef swiftName = llvm::sys::path::stem(defName);
  out << "//===--- " << swiftName << ".swift - Generated diagnostic bindings "
         "---===//\n"
         "//\n"
         "// This source file is part of the Swift.org open source project\n"
         "//\n"
         "// Copyright (c) 2026 Apple Inc. and the Swift project authors\n"
         "// Licensed under Apache License v2.0 with Runtime Library "
         "Exception\n"
         "//\n"
         "// See https://swift.org/LICENSE.txt for license information\n"
         "// See https://swift.org/CONTRIBUTORS.txt for the list of Swift "
         "project authors\n"
         "//\n"
         "//===------------------------------------------------------------"
         "----------===//\n"
         "//\n"
      << "// This file is generated from " << defName << " by\n"
      << "// " << generatorName << ". DO NOT EDIT.\n"
      << "//\n"
         "// Member names are the diagnostic IDs in the .def file converted "
         "to\n"
         "// lowerCamelCase (`expected_expr` becomes `.expectedExpr`). Each\n"
         "// member's documentation names the C++ diagnostic\n"
         "// (`diag::expected_expr`).\n"
         "//\n"
         "//===------------------------------------------------------------"
         "----------===//\n"
         "\n"
         // The members name cases of `swift.DiagID`, which comes from
         // ASTBridging.
         "import ASTBridging\n"
         "\n"
         "extension CompilerDiagnostic {\n"
      << os.str() << "}\n";

  if (!skipped.empty()) {
    out << "\n"
        << "// The following " << skipped.size()
        << " diagnostics are not yet available from Swift,\n"
           "// because their signatures mention argument types that Swift "
           "code\n"
           "// cannot currently construct. To expose one, teach\n"
           "// CompilerDiagnosticArgument (and SwiftArgument in the "
           "generator)\n"
           "// how to bridge the missing type.\n"
           "//\n";
    for (const auto &entry : skipped)
      out << "//   " << entry.first << entry.second << "\n";
  }
  return out.str();
}

} // end anonymous namespace

namespace swift {
namespace diag {

// Each of these adds every diagnostic declared in one .def file to \p writer.
// Each .def file undefines DIAG when it is done, so each defines it anew.
//
// They are in \c swift::diag so that the types in the signatures resolve as
// they do in the declarations of the diagnostics, such as
// \c diag::DeclAttribute.
static void addCommonDiagnostics(BindingsWriter &writer) {
#define DIAG(KIND, ID, Group, Options, Text, Signature)                        \
  writer.add<void Signature>(#ID, #KIND, Text, #Signature);
#include "swift/AST/DiagnosticsCommon.def"
}

static void addParseDiagnostics(BindingsWriter &writer) {
#define DIAG(KIND, ID, Group, Options, Text, Signature)                        \
  writer.add<void Signature>(#ID, #KIND, Text, #Signature);
#include "swift/AST/DiagnosticsParse.def"
}

static void addSemaDiagnostics(BindingsWriter &writer) {
#define DIAG(KIND, ID, Group, Options, Text, Signature)                        \
  writer.add<void Signature>(#ID, #KIND, Text, #Signature);
#include "swift/AST/DiagnosticsSema.def"
}

} // end namespace diag
} // end namespace swift

static llvm::cl::opt<std::string> DefName(
    "def",
    llvm::cl::desc("The .def file to generate bindings for: DiagnosticsCommon, "
                   "DiagnosticsParse or DiagnosticsSema"),
    llvm::cl::value_desc("name"), llvm::cl::Required);

static llvm::cl::opt<std::string>
    OutputFilename("o", llvm::cl::desc("Path of the Swift file to write"),
                   llvm::cl::value_desc("path"), llvm::cl::Required);

int main(int argc, char *argv[]) {
  PROGRAM_START(argc, argv);

  llvm::cl::ParseCommandLineOptions(
      argc, argv, "Swift bindings generator for Diagnostics*.def files\n");

  BindingsWriter writer;
  if (DefName == "DiagnosticsCommon") {
    swift::diag::addCommonDiagnostics(writer);
  } else if (DefName == "DiagnosticsParse") {
    swift::diag::addParseDiagnostics(writer);
  } else if (DefName == "DiagnosticsSema") {
    swift::diag::addSemaDiagnostics(writer);
  } else {
    llvm::errs() << "error: unknown .def file '" << DefName << "'\n";
    return EXIT_FAILURE;
  }
  std::string defPath = "include/swift/AST/" + DefName + ".def";
  auto contents = writer.finish(defPath, "tools/swift-def-to-swift-converter");
  if (!contents)
    return EXIT_FAILURE;

  // Leave the output alone when nothing changed, so that its dependents are
  // not rebuilt.
  if (auto existing = llvm::MemoryBuffer::getFile(OutputFilename)) {
    if ((*existing)->getBuffer() == *contents)
      return EXIT_SUCCESS;
  }

  std::error_code error;
  llvm::raw_fd_ostream output(OutputFilename, error, llvm::sys::fs::OF_None);
  if (error) {
    llvm::errs() << "error: cannot open " << OutputFilename << ": "
                 << error.message() << "\n";
    return EXIT_FAILURE;
  }
  output << *contents;
  return EXIT_SUCCESS;
}
