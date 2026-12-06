//===--- ArgsToFrontendOutputsConverter.cpp -------------------------------===//
// This source file is part of the Swift.org open source project
//
// Copyright (c) 2014 - 2018 Apple Inc. and the Swift project authors
// Licensed under Apache License v2.0 with Runtime Library Exception
//
// See https://swift.org/LICENSE.txt for license information
// See https://swift.org/CONTRIBUTORS.txt for the list of Swift project authors
//
//===----------------------------------------------------------------------===//

#include "ArgsToFrontendOutputsConverter.h"

#include "ArgsToFrontendOptionsConverter.h"
#include "swift/AST/DiagnosticsFrontend.h"
#include "swift/Basic/OutputFileMap.h"
#include "swift/Option/Options.h"
#include "swift/Option/SanitizerOptions.h"
#include "llvm/Option/Arg.h"
#include "llvm/Option/ArgList.h"
#include "llvm/Option/Option.h"
#include "llvm/Remarks/RemarkFormat.h"
#include "llvm/Support/FileSystem.h"
#include "llvm/Support/LineIterator.h"
#include "llvm/Support/Path.h"
#include "llvm/Support/VirtualFileSystem.h"
#include "llvm/TargetParser/Triple.h"

using namespace swift;
using namespace llvm::opt;

/// Only the optimization record in the requested format is written (see
/// SILOptions::OptRecordFormat), so clear the path of the other format.
/// Otherwise, it looks like an output the compilation should produce.
static void clearUnusedOptRecordPath(const ArgList &args,
                                     SupplementaryOutputPaths &paths) {
  auto format = llvm::remarks::Format::YAML;
  if (const Arg *A =
          args.getLastArg(options::OPT_save_optimization_record_EQ)) {
    // An invalid format is diagnosed with the SIL options.
    if (auto formatOrErr = llvm::remarks::parseFormat(A->getValue()))
      format = *formatOrErr;
    else
      llvm::consumeError(formatOrErr.takeError());
  }
  if (format == llvm::remarks::Format::YAML)
    paths.BitstreamOptRecordPath.clear();
  else
    paths.YAMLOptRecordPath.clear();
}

bool ArgsToFrontendOutputsConverter::convert(
    std::vector<std::string> &mainOutputs,
    std::vector<std::string> &mainOutputsForIndexUnits,
    std::vector<SupplementaryOutputPaths> &supplementaryOutputs) {

  std::optional<OutputFilesComputer> ofc = OutputFilesComputer::create(
      Args, Diags, InputsAndOutputs,
      {"output", options::OPT_o, options::OPT_output_filelist, "-o"}, FS);
  if (!ofc)
    return true;
  std::optional<std::vector<std::string>> mains = ofc->computeOutputFiles();
  if (!mains)
    return true;

  std::optional<std::vector<std::string>> indexMains;
  if (Args.hasArg(options::OPT_index_unit_output_path,
                  options::OPT_index_unit_output_path_filelist)) {
    std::optional<OutputFilesComputer> iuofc = OutputFilesComputer::create(
        Args, Diags, InputsAndOutputs,
        {"index unit output path", options::OPT_index_unit_output_path,
         options::OPT_index_unit_output_path_filelist,
         "-index-unit-output-path"},
        FS);
    if (!iuofc)
      return true;
    indexMains = iuofc->computeOutputFiles();
    if (!indexMains)
      return true;

    assert(mains->size() == indexMains->size() && "checks not equivalent?");
  }

  std::optional<std::vector<SupplementaryOutputPaths>> supplementaries =
      SupplementaryOutputPathsComputer(Args, Diags, FS, InputsAndOutputs,
                                       *mains, ModuleName)
          .computeOutputPaths();
  if (!supplementaries)
    return true;

  mainOutputs = std::move(*mains);
  if (indexMains)
    mainOutputsForIndexUnits = std::move(*indexMains);
  supplementaryOutputs = std::move(*supplementaries);
  return false;
}

std::optional<std::vector<std::string>>
ArgsToFrontendOutputsConverter::readOutputFileList(const StringRef filelistPath,
                                                   DiagnosticEngine &diags,
                                                   llvm::vfs::FileSystem &fs) {
  llvm::ErrorOr<std::unique_ptr<llvm::MemoryBuffer>> buffer =
      fs.getBufferForFile(filelistPath);
  if (!buffer) {
    diags.diagnose(SourceLoc(), diag::cannot_open_file, filelistPath,
                   buffer.getError().message());
    return std::nullopt;
  }
  std::vector<std::string> outputFiles;
  for (StringRef line : make_range(llvm::line_iterator(*buffer.get()), {})) {
    outputFiles.push_back(line.str());
  }
  return outputFiles;
}

std::optional<std::vector<std::string>>
OutputFilesComputer::getOutputFilenamesFromCommandLineOrFilelist(
    const ArgList &args, DiagnosticEngine &diags, options::ID singleOpt,
    options::ID filelistOpt, llvm::vfs::FileSystem &fs) {
  if (const Arg *A = args.getLastArg(filelistOpt)) {
    assert(!args.hasArg(singleOpt) &&
           "don't use -o with -output-filelist or -index-unit-output-path with "
           " -index-unit-output-filelist");
    return ArgsToFrontendOutputsConverter::readOutputFileList(A->getValue(),
                                                              diags, fs);
  }
  return args.getAllArgValues(singleOpt);
}

std::optional<OutputFilesComputer>
OutputFilesComputer::create(const llvm::opt::ArgList &args,
                            DiagnosticEngine &diags,
                            const FrontendInputsAndOutputs &inputsAndOutputs,
                            OutputOptInfo optInfo, llvm::vfs::FileSystem &fs) {
  std::optional<std::vector<std::string>> outputArguments =
      getOutputFilenamesFromCommandLineOrFilelist(args, diags, optInfo.SingleID,
                                                  optInfo.FilelistID, fs);
  if (!outputArguments)
    return std::nullopt;
  auto isDirectory = [&](StringRef path) {
    auto status = fs.status(path);
    return status && status->isDirectory();
  };
  const StringRef outputDirectoryArgument =
      outputArguments->size() == 1 && isDirectory(outputArguments->front())
          ? StringRef(outputArguments->front())
          : StringRef();
  ArrayRef<std::string> outputFileArguments =
      outputDirectoryArgument.empty() ? ArrayRef<std::string>(*outputArguments)
                                      : ArrayRef<std::string>();
  const StringRef firstInput =
      inputsAndOutputs.hasSingleInput()
          ? StringRef(inputsAndOutputs.getFilenameOfFirstInput())
          : StringRef();
  const FrontendOptions::ActionType requestedAction =
      ArgsToFrontendOptionsConverter::determineRequestedAction(args);

  if (!outputFileArguments.empty() &&
      outputFileArguments.size() !=
          inputsAndOutputs.countOfInputsProducingMainOutputs()) {
    diags.diagnose(
        SourceLoc(),
        diag::error_if_any_output_files_are_specified_they_all_must_be,
        optInfo.PrettyName);
    return std::nullopt;
  }

  const file_types::ID outputType =
      FrontendOptions::formatForPrincipalOutputFileForAction(requestedAction);

  return OutputFilesComputer(
      diags, inputsAndOutputs, std::move(outputFileArguments),
      outputDirectoryArgument, firstInput, requestedAction,
      args.getLastArg(options::OPT_module_name),
      file_types::getExtension(outputType),
      FrontendOptions::doesActionProduceTextualOutput(requestedAction),
      optInfo);
}

OutputFilesComputer::OutputFilesComputer(
    DiagnosticEngine &diags,
    const FrontendInputsAndOutputs &inputsAndOutputs,
    std::vector<std::string> outputFileArguments,
    const StringRef outputDirectoryArgument, const StringRef firstInput,
    const FrontendOptions::ActionType requestedAction,
    const llvm::opt::Arg *moduleNameArg, const StringRef suffix,
    const bool hasTextualOutput, OutputOptInfo optInfo)
    : Diags(diags), InputsAndOutputs(inputsAndOutputs),
      OutputFileArguments(outputFileArguments),
      OutputDirectoryArgument(outputDirectoryArgument), FirstInput(firstInput),
      RequestedAction(requestedAction), ModuleNameArg(moduleNameArg),
      Suffix(suffix), HasTextualOutput(hasTextualOutput),
      OutputInfo(optInfo) {}

std::optional<std::vector<std::string>>
OutputFilesComputer::computeOutputFiles() const {
  std::vector<std::string> outputFiles;
  unsigned i = 0;
  bool hadError = InputsAndOutputs.forEachInputProducingAMainOutputFile(
      [&](const InputFile &input) -> bool {

        StringRef outputArg = OutputFileArguments.empty()
                                  ? StringRef()
                                  : StringRef(OutputFileArguments[i++]);

        std::optional<std::string> outputFile =
            computeOutputFile(outputArg, input);
        if (!outputFile)
          return true;
        outputFiles.push_back(*outputFile);
        return false;
      });
  return hadError ? std::nullopt
                  : std::optional<std::vector<std::string>>(outputFiles);
}

std::optional<std::string>
OutputFilesComputer::computeOutputFile(StringRef outputArg,
                                       const InputFile &input) const {
  // Return an empty string to signify no output.
  // The frontend does not currently produce a diagnostic
  // if a -o argument is present for such an action
  // for instance swiftc -frontend -o foo -interpret foo.swift
  if (!FrontendOptions::doesActionProduceOutput(RequestedAction))
    return std::string();

  if (!OutputDirectoryArgument.empty())
    return deriveOutputFileForDirectory(input);

  if (!outputArg.empty())
    return outputArg.str();

  return deriveOutputFileFromInput(input);
}

std::optional<std::string>
OutputFilesComputer::deriveOutputFileFromInput(const InputFile &input) const {
  if (input.getFileName() == "-" || HasTextualOutput)
    return std::string("-");

  std::string baseName = determineBaseNameOfOutput(input);
  if (baseName.empty()) {
    // Assuming FrontendOptions::doesActionProduceOutput(RequestedAction)
    Diags.diagnose(SourceLoc(), diag::error_no_output_filename_specified,
                   OutputInfo.PrettyName);
    return std::nullopt;
  }
  return deriveOutputFileFromParts("", baseName);
}

std::optional<std::string> OutputFilesComputer::deriveOutputFileForDirectory(
    const InputFile &input) const {
  std::string baseName = determineBaseNameOfOutput(input);
  if (baseName.empty()) {
    Diags.diagnose(SourceLoc(), diag::error_implicit_output_file_is_directory,
                   OutputDirectoryArgument, OutputInfo.SingleOptSpelling);
    return std::nullopt;
  }
  return deriveOutputFileFromParts(OutputDirectoryArgument, baseName);
}

std::string
OutputFilesComputer::determineBaseNameOfOutput(const InputFile &input) const {
  std::string nameToStem =
      input.isPrimary()
          ? input.getFileName()
          : ModuleNameArg ? ModuleNameArg->getValue() : FirstInput;
  return llvm::sys::path::stem(nameToStem).str();
}

std::string
OutputFilesComputer::deriveOutputFileFromParts(StringRef dir,
                                               StringRef base) const {
  assert(!base.empty());
  llvm::SmallString<128> path(dir);
  llvm::sys::path::append(path, base);
  llvm::sys::path::replace_extension(path, Suffix);
  return std::string(path.str());
}

SupplementaryOutputPathsComputer::SupplementaryOutputPathsComputer(
    const ArgList &args, DiagnosticEngine &diags, llvm::vfs::FileSystem &fs,
    const FrontendInputsAndOutputs &inputsAndOutputs,
    ArrayRef<std::string> outputFiles, StringRef moduleName)
    : Args(args), Diags(diags), FS(fs), InputsAndOutputs(inputsAndOutputs),
      OutputFiles(outputFiles), ModuleName(moduleName),
      RequestedAction(
          ArgsToFrontendOptionsConverter::determineRequestedAction(Args)) {}

std::optional<std::vector<SupplementaryOutputPaths>>
SupplementaryOutputPathsComputer::computeOutputPaths() const {
  std::optional<std::vector<SupplementaryOutputPaths>> pathsFromUser =
      Args.hasArg(options::OPT_supplementary_output_file_map)
          ? readSupplementaryOutputFileMap()
          : getSupplementaryOutputPathsFromArguments();
  if (!pathsFromUser)
    return std::nullopt;

  if (InputsAndOutputs.hasPrimaryInputs())
    assert(OutputFiles.size() == pathsFromUser->size());
  else {
    if (!InputsAndOutputs.isSingleThreadedWMO()) {
      assert(OutputFiles.size() == InputsAndOutputs.inputCount());
    }
    assert(pathsFromUser->size() == 1 ||
           pathsFromUser->size() == InputsAndOutputs.inputCount());
  }

  // For other cases, process the paths normally
  std::vector<SupplementaryOutputPaths> outputPaths;
  unsigned i = 0;
  bool hadError = false;

  // In multi-threaded WMO with supplementary output file map, we have paths
  // for all inputs, so process them all through computeOutputPathsForOneInput
  if (!InputsAndOutputs.hasPrimaryInputs() && OutputFiles.size() > 1 &&
      pathsFromUser->size() == InputsAndOutputs.inputCount()) {
    hadError = InputsAndOutputs.forEachInput([&](const InputFile &input) -> bool {
      if (auto suppPaths = computeOutputPathsForOneInput(
              OutputFiles[i], (*pathsFromUser)[i], input)) {
        ++i;
        outputPaths.push_back(*suppPaths);
        return false;
      }
      return true;
    });
  } else {
    // Standard path: process inputs that produce supplementary output
    hadError = InputsAndOutputs.forEachInputProducingSupplementaryOutput(
        [&](const InputFile &input) -> bool {
          if (auto suppPaths = computeOutputPathsForOneInput(
                  OutputFiles[i], (*pathsFromUser)[i], input)) {
            ++i;
            outputPaths.push_back(*suppPaths);
            return false;
          }
          return true;
        });
  }
  if (hadError)
    return std::nullopt;

  // In WMO mode without supplementary output file map, compute supplementary
  // output paths for optimization records for inputs beyond the first one.
  if (!InputsAndOutputs.hasPrimaryInputs() && OutputFiles.size() > 1 &&
      pathsFromUser->size() != InputsAndOutputs.inputCount()) {
    unsigned i = 0;
    InputsAndOutputs.forEachInput([&](const InputFile &input) -> bool {
      // First input is already computed.
      if (InputsAndOutputs.firstInput().getFileName() == input.getFileName()) {
        ++i;
        return false;
      }
      SupplementaryOutputPaths outputs;

      // Compute auxiliar opt record paths.
      if(OutputFiles.size() > 1) {
        StringRef defaultSupplementaryOutputPathExcludingExtension =
            deriveDefaultSupplementaryOutputPathExcludingExtension(
              OutputFiles[i], input);

        auto YAMLOptRecordPath = determineSupplementaryOutputFilename(
          options::OPT_save_optimization_record,
          "",
          file_types::TY_YAMLOptRecord, "",
          defaultSupplementaryOutputPathExcludingExtension, true);
        outputs.YAMLOptRecordPath = YAMLOptRecordPath;

        auto bitstreamOptRecordPath = determineSupplementaryOutputFilename(
          options::OPT_save_optimization_record,
          "",
          file_types::TY_BitstreamOptRecord, "",
          defaultSupplementaryOutputPathExcludingExtension, true);

        outputs.BitstreamOptRecordPath = bitstreamOptRecordPath;
        clearUnusedOptRecordPath(Args, outputs);
      }

      outputPaths.emplace_back(std::move(outputs));
      ++i;
      return false;
    });
  }
  return outputPaths;
}

std::optional<std::vector<SupplementaryOutputPaths>>
SupplementaryOutputPathsComputer::getSupplementaryOutputPathsFromArguments()
    const {

  auto clangHeaderOutput = getSupplementaryFilenamesFromArguments(
      options::OPT_emit_objc_header_path);
  auto moduleOutput =
      getSupplementaryFilenamesFromArguments(options::OPT_emit_module_path);
  auto moduleDocOutput =
      getSupplementaryFilenamesFromArguments(options::OPT_emit_module_doc_path);
  auto dependenciesFile = getSupplementaryFilenamesFromArguments(
      options::OPT_emit_dependencies_path);
  auto referenceDependenciesFile = getSupplementaryFilenamesFromArguments(
      options::OPT_emit_reference_dependencies_path);
  auto serializedDiagnostics = getSupplementaryFilenamesFromArguments(
      options::OPT_serialize_diagnostics_path);
  auto loadedModuleTrace = getSupplementaryFilenamesFromArguments(
      options::OPT_emit_loaded_module_trace_path);
  auto TBD = getSupplementaryFilenamesFromArguments(options::OPT_emit_tbd_path);
  auto moduleInterfaceOutput = getSupplementaryFilenamesFromArguments(
      options::OPT_emit_module_interface_path);
  auto privateModuleInterfaceOutput = getSupplementaryFilenamesFromArguments(
      options::OPT_emit_private_module_interface_path);
  auto packageModuleInterfaceOutput = getSupplementaryFilenamesFromArguments(options::OPT_emit_package_module_interface_path);
  auto moduleSourceInfoOutput = getSupplementaryFilenamesFromArguments(
      options::OPT_emit_module_source_info_path);
  auto moduleSummaryOutput = getSupplementaryFilenamesFromArguments(
      options::OPT_emit_module_summary_path);
  auto abiDescriptorOutput = getSupplementaryFilenamesFromArguments(
      options::OPT_emit_abi_descriptor_path);
  auto apiDescriptorOutput = getSupplementaryFilenamesFromArguments(
      options::OPT_emit_api_descriptor_path);
  auto constValuesOutput = getSupplementaryFilenamesFromArguments(
      options::OPT_emit_const_values_path);
  auto moduleSemanticInfoOutput = getSupplementaryFilenamesFromArguments(
      options::OPT_emit_module_semantic_info_path);
  auto optRecordOutput = getSupplementaryFilenamesFromArguments(
      options::OPT_save_optimization_record_path);
  auto silOutput =
      getSupplementaryFilenamesFromArguments(options::OPT_sil_output_path);
  auto irOutput =
      getSupplementaryFilenamesFromArguments(options::OPT_ir_output_path);
  if (!clangHeaderOutput || !moduleOutput || !moduleDocOutput ||
      !dependenciesFile || !referenceDependenciesFile ||
      !serializedDiagnostics || !loadedModuleTrace || !TBD ||
      !moduleInterfaceOutput || !privateModuleInterfaceOutput ||
      !packageModuleInterfaceOutput || !moduleSourceInfoOutput ||
      !moduleSummaryOutput || !abiDescriptorOutput ||
      !moduleSemanticInfoOutput || !optRecordOutput || !silOutput ||
      !irOutput) {
    return std::nullopt;
  }
  std::vector<SupplementaryOutputPaths> result;

  // In WMO mode with multiple IR output paths, we need to create one
  // SupplementaryOutputPaths per input file, not just one for the module
  unsigned N = InputsAndOutputs.countOfFilesProducingSupplementaryOutput();
  if (!InputsAndOutputs.hasPrimaryInputs() && irOutput->size() > 1) {
    // WMO mode with multiple IR outputs: use input count instead of 1
    N = InputsAndOutputs.inputCount();
  }

  // Find the index of SIL output path matching module name
  auto findSILIndexForModuleName = [&]() -> unsigned {
    if (!InputsAndOutputs.hasPrimaryInputs() && silOutput->size() > 1) {
      // In WMO mode with multiple SIL output paths, find the one whose matches
      // module name
      for (unsigned i = 0; i < silOutput->size(); ++i) {
        StringRef silPath = (*silOutput)[i];
        if (!silPath.empty()) {
          StringRef basename = llvm::sys::path::stem(silPath);
          if (basename == ModuleName) {
            return i;
          }
        }
      }
      // If no match found, fall back to first
      return 0;
    }
    return 0;
  };

  unsigned silOutputIndex = findSILIndexForModuleName();

  // In multi-threaded WMO, N is the number of inputs, but the per-file outputs
  // can have fewer paths, for example no optimization record path when only IR
  // is requested. Use an empty path for the inputs that have none.
  auto getPerFilePath = [](const std::vector<std::string> &paths,
                           unsigned index) -> std::string {
    return index < paths.size() ? paths[index] : std::string();
  };

  for (unsigned i = 0; i < N; ++i) {
    SupplementaryOutputPaths sop;
    // In multi-threaded WMO with multiple IR outputs, most supplementary outputs
    // are per-module (size 1), only IR is per-file. Use index 0 for module outputs.
    unsigned moduleIndex = (!InputsAndOutputs.hasPrimaryInputs() && irOutput->size() > 1) ? 0 : i;
    sop.ClangHeaderOutputPath = (*clangHeaderOutput)[moduleIndex];
    sop.ModuleOutputPath = (*moduleOutput)[moduleIndex];
    sop.ModuleDocOutputPath = (*moduleDocOutput)[moduleIndex];
    sop.DependenciesFilePath = (*dependenciesFile)[moduleIndex];
    sop.ReferenceDependenciesFilePath = (*referenceDependenciesFile)[moduleIndex];
    sop.LLVMBitcodeDiagnosticsPath = (*serializedDiagnostics)[moduleIndex];
    sop.SARIFDiagnosticsPath = (*serializedDiagnostics)[moduleIndex];
    sop.LoadedModuleTracePath = (*loadedModuleTrace)[moduleIndex];
    sop.TBDPath = (*TBD)[moduleIndex];
    sop.ModuleInterfaceOutputPath = (*moduleInterfaceOutput)[moduleIndex];
    sop.PrivateModuleInterfaceOutputPath = (*privateModuleInterfaceOutput)[moduleIndex];
    sop.PackageModuleInterfaceOutputPath = (*packageModuleInterfaceOutput)[moduleIndex];
    sop.ModuleSourceInfoOutputPath = (*moduleSourceInfoOutput)[moduleIndex];
    sop.ModuleSummaryOutputPath = (*moduleSummaryOutput)[moduleIndex];
    sop.ABIDescriptorOutputPath = (*abiDescriptorOutput)[moduleIndex];
    sop.APIDescriptorOutputPath = (*apiDescriptorOutput)[moduleIndex];
    sop.ConstValuesOutputPath = (*constValuesOutput)[moduleIndex];
    sop.ModuleSemanticInfoOutputPath = (*moduleSemanticInfoOutput)[moduleIndex];
    // Optimization record paths are per-file in multi-threaded WMO, like IR
    sop.YAMLOptRecordPath = getPerFilePath(*optRecordOutput, i);
    sop.BitstreamOptRecordPath = getPerFilePath(*optRecordOutput, i);
    sop.SILOutputPath = (*silOutput)[silOutputIndex];
    sop.LLVMIROutputPath = getPerFilePath(*irOutput, i);
    result.push_back(sop);
  }
  return result;
}

// Extend this routine for filelists if/when we have them.

std::optional<std::vector<std::string>>
SupplementaryOutputPathsComputer::getSupplementaryFilenamesFromArguments(
    options::ID pathID) const {
  std::vector<std::string> paths = Args.getAllArgValues(pathID);

  const unsigned N =
      InputsAndOutputs.countOfFilesProducingSupplementaryOutput();

  if (paths.size() == N)
    return paths;
  else if (pathID == options::OPT_emit_loaded_module_trace_path &&
           paths.size() < N) {
    // We only need one file to output the module trace file because they
    // are all equivalent. Add additional empty output paths for module trace to
    // make sure the compiler won't panic for diag::error_wrong_number_of_arguments.
    for(unsigned I = paths.size(); I != N; I ++)
      paths.emplace_back();
    return paths;
  }
  // Special handling for IR and optimization record output paths: allow multiple paths per file
  // type. Note: SIL is NOT included here because in WMO mode, SIL is generated once
  // per module, not per source file.
  else if ((pathID == options::OPT_ir_output_path ||
            pathID == options::OPT_save_optimization_record_path) &&
           paths.size() > N) {
    // For parallel compilation, we can have multiple IR/opt-record output paths
    // so return all the paths.
    return paths;
  }

  if (paths.empty()) {
    // For IR and optimization records in multi-threaded WMO, we need one entry per input file.
    // Check if WMO is enabled and we have multiple output files (multi-threaded WMO).
    if ((pathID == options::OPT_ir_output_path ||
         pathID == options::OPT_save_optimization_record_path) &&
        Args.hasArg(options::OPT_whole_module_optimization) &&
        OutputFiles.size() > 1) {
      return std::vector<std::string>(OutputFiles.size(), std::string());
    }
    return std::vector<std::string>(N, std::string());
  }

  Diags.diagnose(SourceLoc(), diag::error_wrong_number_of_arguments,
                 Args.getLastArg(pathID)->getOption().getPrefixedName(), N,
                 paths.size());
  return std::nullopt;
}

static bool shouldEmitFineModuleTrace(FrontendOptions::ActionType action) {
  // Only full compilation jobs should emit fine module tracing file.
  // Other partial compilation jobs, such as emitting modules, only typecheck partially
  // so walking into every function bodies may be risky.
  switch(action) {
  case swift::FrontendOptions::ActionType::Typecheck:
  case swift::FrontendOptions::ActionType::EmitSILGen:
  case swift::FrontendOptions::ActionType::EmitSILGenOSSA:
  case swift::FrontendOptions::ActionType::EmitSIL:
  case swift::FrontendOptions::ActionType::EmitAssembly:
  case swift::FrontendOptions::ActionType::EmitLoweredSIL:
  case swift::FrontendOptions::ActionType::EmitIRGen:
  case swift::FrontendOptions::ActionType::EmitIR:
  case swift::FrontendOptions::ActionType::EmitBC:
  case swift::FrontendOptions::ActionType::EmitObject:
    return true;
  case swift::FrontendOptions::ActionType::NoneAction:
  case swift::FrontendOptions::ActionType::Parse:
  case swift::FrontendOptions::ActionType::ResolveImports:
  case swift::FrontendOptions::ActionType::DumpParse:
  case swift::FrontendOptions::ActionType::DumpInterfaceHash:
  case swift::FrontendOptions::ActionType::DumpAST:
  case swift::FrontendOptions::ActionType::PrintAST:
  case swift::FrontendOptions::ActionType::PrintASTDecl:
  case swift::FrontendOptions::ActionType::DumpScopeMaps:
  case swift::FrontendOptions::ActionType::EmitImportedModules:
  case swift::FrontendOptions::ActionType::EmitPCH:
  case swift::FrontendOptions::ActionType::EmitModuleOnly:
  case swift::FrontendOptions::ActionType::MergeModules:
  case swift::FrontendOptions::ActionType::CompileModuleFromInterface:
  case swift::FrontendOptions::ActionType::TypecheckModuleFromInterface:
  case swift::FrontendOptions::ActionType::EmitSIBGen:
  case swift::FrontendOptions::ActionType::EmitSIB:
  case swift::FrontendOptions::ActionType::Immediate:
  case swift::FrontendOptions::ActionType::REPL:
  case swift::FrontendOptions::ActionType::DumpTypeInfo:
  case swift::FrontendOptions::ActionType::EmitPCM:
  case swift::FrontendOptions::ActionType::DumpPCM:
  case swift::FrontendOptions::ActionType::ScanDependencies:
  case swift::FrontendOptions::ActionType::PrintVersion:
  case swift::FrontendOptions::ActionType::PrintArguments:
  case swift::FrontendOptions::ActionType::EmitPolyglotAST:
    return false;
  }
  llvm_unreachable("covered switch");
}

/// Whether diagnostics are serialized as SARIF rather than in the binary
/// format, as requested by -serialize-diagnostics=<format>.
static bool serializesDiagnosticsAsSARIF(const llvm::opt::ArgList &Args) {
  const llvm::opt::Arg *A =
      Args.getLastArg(options::OPT_serialize_diagnostics_EQ);
  return A && StringRef(A->getValue()) == "sarif";
}

std::optional<SupplementaryOutputPaths>
SupplementaryOutputPathsComputer::computeOutputPathsForOneInput(
    StringRef outputFile, const SupplementaryOutputPaths &pathsFromArguments,
    const InputFile &input) const {
  StringRef defaultSupplementaryOutputPathExcludingExtension =
      deriveDefaultSupplementaryOutputPathExcludingExtension(outputFile, input);

  using namespace options;

  auto dependenciesFilePath = determineSupplementaryOutputFilename(
      OPT_emit_dependencies, pathsFromArguments.DependenciesFilePath,
      file_types::TY_Dependencies, "",
      defaultSupplementaryOutputPathExcludingExtension);

  auto referenceDependenciesFilePath = determineSupplementaryOutputFilename(
      OPT_emit_reference_dependencies,
      pathsFromArguments.ReferenceDependenciesFilePath,
      file_types::TY_SwiftDeps, "",
      defaultSupplementaryOutputPathExcludingExtension);

  auto constValuesOutputPath = determineSupplementaryOutputFilename(
      OPT_emit_const_values,
      pathsFromArguments.ConstValuesOutputPath,
      file_types::TY_ConstValues, "",
      defaultSupplementaryOutputPathExcludingExtension);

  // Diagnostics are serialized in one format per invocation, so only the
  // requested format contributes a path. The other is left empty, so that it
  // is not reported as an output of the compilation.
  const bool serializeAsSARIF = serializesDiagnosticsAsSARIF(Args);

  auto serializedDiagnosticsPath =
      serializeAsSARIF ? std::string()
                       : determineSupplementaryOutputFilename(
                             OPT_serialize_diagnostics,
                             pathsFromArguments.LLVMBitcodeDiagnosticsPath,
                             file_types::TY_SerializedDiagnostics, "",
                             defaultSupplementaryOutputPathExcludingExtension);

  auto sarifDiagnosticsPath =
      serializeAsSARIF ? determineSupplementaryOutputFilename(
                             OPT_serialize_diagnostics,
                             pathsFromArguments.SARIFDiagnosticsPath,
                             file_types::TY_SARIFDiagnostics, "",
                             defaultSupplementaryOutputPathExcludingExtension)
                       : std::string();

  // There is no non-path form of -emit-fixits-path
  auto fixItsOutputPath = pathsFromArguments.FixItsOutputPath;

  auto clangHeaderOutputPath = determineSupplementaryOutputFilename(
      OPT_emit_objc_header, pathsFromArguments.ClangHeaderOutputPath,
      file_types::TY_ClangHeader, "",
      defaultSupplementaryOutputPathExcludingExtension);

  auto loadedModuleTracePath = determineSupplementaryOutputFilename(
      OPT_emit_loaded_module_trace, pathsFromArguments.LoadedModuleTracePath,
      file_types::TY_ModuleTrace, "",
      defaultSupplementaryOutputPathExcludingExtension);

  // We piggy-back on the loadedModuleTracePath to decide (1) whether
  // to emit the fine module Trace file, and (2) where to emit the fine module
  // trace file if the path isn't explicitly given by
  // SWIFT_COMPILER_FINE_GRAINED_TRACE_PATH.
  // FIXME: we probably need to move this to a frontend argument.
  llvm::SmallString<128> FineModuleTracePath;
  if (!loadedModuleTracePath.empty() &&
      shouldEmitFineModuleTrace(RequestedAction) &&
      !Args.hasArg(OPT_disable_fine_module_tracing)) {
    if (const char *P = ::getenv("SWIFT_COMPILER_FINE_GRAINED_TRACE_PATH")) {
      StringRef FilePath = P;
      llvm::sys::path::append(FineModuleTracePath, FilePath);
    } else {
      llvm::sys::path::append(FineModuleTracePath, loadedModuleTracePath);
      llvm::sys::path::remove_filename(FineModuleTracePath);
      llvm::sys::path::append(FineModuleTracePath,
                              ".SWIFT_FINE_DEPENDENCY_TRACE.json");
    }
  }

  auto tbdPath = determineSupplementaryOutputFilename(
      OPT_emit_tbd, pathsFromArguments.TBDPath, file_types::TY_TBD, "",
      defaultSupplementaryOutputPathExcludingExtension);

  auto moduleDocOutputPath = determineSupplementaryOutputFilename(
      OPT_emit_module_doc, pathsFromArguments.ModuleDocOutputPath,
      file_types::TY_SwiftModuleDocFile, "",
      defaultSupplementaryOutputPathExcludingExtension);

  auto moduleSourceInfoOutputPath = determineSupplementaryOutputFilename(
      OPT_emit_module_source_info, pathsFromArguments.ModuleSourceInfoOutputPath,
      file_types::TY_SwiftSourceInfoFile, "",
      defaultSupplementaryOutputPathExcludingExtension);
  auto moduleSummaryOutputPath = determineSupplementaryOutputFilename(
      OPT_emit_module_summary, pathsFromArguments.ModuleSummaryOutputPath,
      file_types::TY_SwiftModuleSummaryFile, "",
      defaultSupplementaryOutputPathExcludingExtension);

  // There is no non-path form of -emit-interface-path
  auto ModuleInterfaceOutputPath =
      pathsFromArguments.ModuleInterfaceOutputPath;
  auto PrivateModuleInterfaceOutputPath =
      pathsFromArguments.PrivateModuleInterfaceOutputPath;
  auto PackageModuleInterfaceOutputPath =
      pathsFromArguments.PackageModuleInterfaceOutputPath;

  // There is no non-path form of -emit-abi-descriptor-path
  auto ABIDescriptorOutputPath = pathsFromArguments.ABIDescriptorOutputPath;

  // There is no non-path form of -emit-api-descriptor-path
  auto APIDescriptorOutputPath = pathsFromArguments.APIDescriptorOutputPath;

  // There is no non-path form of -emit-module-semantic-info-path
  auto ModuleSemanticInfoOutputPath =
      pathsFromArguments.ModuleSemanticInfoOutputPath;

  ID emitModuleOption;
  std::string moduleExtension;
  std::string mainOutputIfUsableForModule;
  deriveModulePathParameters(outputFile, emitModuleOption, moduleExtension,
                             mainOutputIfUsableForModule);

  auto moduleOutputPath = determineSupplementaryOutputFilename(
      emitModuleOption, pathsFromArguments.ModuleOutputPath,
      file_types::TY_SwiftModuleFile, mainOutputIfUsableForModule,
      defaultSupplementaryOutputPathExcludingExtension);

  auto YAMLOptRecordPath = determineSupplementaryOutputFilename(
      OPT_save_optimization_record, pathsFromArguments.YAMLOptRecordPath,
      file_types::TY_YAMLOptRecord, "",
      defaultSupplementaryOutputPathExcludingExtension);
  auto bitstreamOptRecordPath = determineSupplementaryOutputFilename(
      OPT_save_optimization_record, pathsFromArguments.BitstreamOptRecordPath,
      file_types::TY_BitstreamOptRecord, "",
      defaultSupplementaryOutputPathExcludingExtension);

  auto SILOutputPath = pathsFromArguments.SILOutputPath;
  auto LLVMIROutputPath = pathsFromArguments.LLVMIROutputPath;

  SupplementaryOutputPaths sop;
  sop.ClangHeaderOutputPath = clangHeaderOutputPath;
  sop.ModuleOutputPath = moduleOutputPath;
  sop.ModuleDocOutputPath = moduleDocOutputPath;
  sop.DependenciesFilePath = dependenciesFilePath;
  sop.ReferenceDependenciesFilePath = referenceDependenciesFilePath;
  sop.LLVMBitcodeDiagnosticsPath = serializedDiagnosticsPath;
  sop.SARIFDiagnosticsPath = sarifDiagnosticsPath;
  sop.FixItsOutputPath = fixItsOutputPath;
  sop.LoadedModuleTracePath = loadedModuleTracePath;
  sop.FineModuleTracePath = FineModuleTracePath.str().str();
  sop.TBDPath = tbdPath;
  sop.ModuleInterfaceOutputPath = ModuleInterfaceOutputPath;
  sop.PrivateModuleInterfaceOutputPath = PrivateModuleInterfaceOutputPath;
  sop.PackageModuleInterfaceOutputPath = PackageModuleInterfaceOutputPath;
  sop.ModuleSourceInfoOutputPath = moduleSourceInfoOutputPath;
  sop.ModuleSummaryOutputPath = moduleSummaryOutputPath;
  sop.ABIDescriptorOutputPath = ABIDescriptorOutputPath;
  sop.APIDescriptorOutputPath = APIDescriptorOutputPath;
  sop.ConstValuesOutputPath = constValuesOutputPath;
  sop.ModuleSemanticInfoOutputPath = ModuleSemanticInfoOutputPath;
  sop.YAMLOptRecordPath = YAMLOptRecordPath;
  sop.BitstreamOptRecordPath = bitstreamOptRecordPath;
  sop.SILOutputPath = SILOutputPath;
  sop.LLVMIROutputPath = LLVMIROutputPath;
  clearUnusedOptRecordPath(Args, sop);
  return sop;
}

StringRef SupplementaryOutputPathsComputer::
    deriveDefaultSupplementaryOutputPathExcludingExtension(
        StringRef outputFilename, const InputFile &input) const {
  // Put the supplementary output file next to the output file if possible.
  if (!outputFilename.empty() && outputFilename != "-")
    return outputFilename;

  if (input.isPrimary() && input.getFileName() != "-")
    return llvm::sys::path::filename(input.getFileName());

  return ModuleName;
}

std::string
SupplementaryOutputPathsComputer::determineSupplementaryOutputFilename(
    options::ID emitOpt, std::string pathFromArguments, file_types::ID type,
    StringRef mainOutputIfUsable,
    StringRef defaultSupplementaryOutputPathExcludingExtension,
    bool forceDefaultSupplementaryOutputPathExcludingExtension) const {

  auto hasEmitOptArg = [&] () -> bool {
    if (Args.hasArg(emitOpt))
      return true;
    if (emitOpt == options::OPT_save_optimization_record &&
        Args.hasArg(options::OPT_save_optimization_record_EQ))
      return true;
    if (emitOpt == options::OPT_serialize_diagnostics &&
        Args.hasArg(options::OPT_serialize_diagnostics_EQ))
      return true;
    return false;
  };

  auto computeDefaultSupplementaryOutputPathExcludingExtension =
    [&] () -> std::string {
      llvm::SmallString<128> path(
        defaultSupplementaryOutputPathExcludingExtension);

      llvm::sys::path::replace_extension(path, file_types::getExtension(type));
      return path.str().str();
    };

  if (forceDefaultSupplementaryOutputPathExcludingExtension) {
    if (!hasEmitOptArg()) {
      return std::string();
    }
    return computeDefaultSupplementaryOutputPathExcludingExtension();
  }

  if (!pathFromArguments.empty())
    return pathFromArguments;

  if (!hasEmitOptArg())
    return std::string();

  if (!mainOutputIfUsable.empty()) {
    return mainOutputIfUsable.str();
  }

  return computeDefaultSupplementaryOutputPathExcludingExtension();
}

void SupplementaryOutputPathsComputer::deriveModulePathParameters(
    StringRef mainOutputFile, options::ID &emitOption, std::string &extension,
    std::string &mainOutputIfUsable) const {

  bool isSIB = RequestedAction == FrontendOptions::ActionType::EmitSIB ||
               RequestedAction == FrontendOptions::ActionType::EmitSIBGen;

  emitOption = !isSIB ? options::OPT_emit_module
                      : RequestedAction == FrontendOptions::ActionType::EmitSIB
                            ? options::OPT_emit_sib
                            : options::OPT_emit_sibgen;

  bool canUseMainOutputForModule =
      RequestedAction == FrontendOptions::ActionType::MergeModules ||
      RequestedAction == FrontendOptions::ActionType::EmitModuleOnly || isSIB;

  extension = file_types::getExtension(isSIB ? file_types::TY_SIB
                                             : file_types::TY_SwiftModuleFile)
                  .str();

  mainOutputIfUsable = canUseMainOutputForModule && !OutputFiles.empty()
                           ? mainOutputFile.str()
                           : "";
}

static SupplementaryOutputPaths
createFromTypeToPathMap(const TypeToPathMap *map) {
  SupplementaryOutputPaths paths;
  if (!map)
    return paths;
  const std::pair<file_types::ID, std::string &> typesAndStrings[] = {
#define OUTPUT(NAME, TYPE) {file_types::TYPE, paths.NAME},
#include "swift/Basic/SupplementaryOutputPaths.def"
#undef OUTPUT
  };
  for (const std::pair<file_types::ID, std::string &> &typeAndString :
       typesAndStrings) {
    auto const out = map->find(typeAndString.first);
    typeAndString.second = out == map->end() ? "" : out->second;
  }
  return paths;
}

std::optional<std::vector<SupplementaryOutputPaths>>
SupplementaryOutputPathsComputer::readSupplementaryOutputFileMap() const {
  if (Arg *A = Args.getLastArg(
          options::OPT_emit_objc_header_path, options::OPT_emit_module_path,
          options::OPT_emit_module_doc_path,
          options::OPT_emit_dependencies_path,
          options::OPT_emit_reference_dependencies_path,
          options::OPT_serialize_diagnostics_path,
          options::OPT_emit_loaded_module_trace_path,
          options::OPT_emit_module_interface_path,
          options::OPT_emit_private_module_interface_path,
          options::OPT_emit_package_module_interface_path,
          options::OPT_emit_module_source_info_path, options::OPT_emit_tbd_path,
          options::OPT_sil_output_path, options::OPT_ir_output_path)) {
    Diags.diagnose(SourceLoc(),
                   diag::error_cannot_have_supplementary_outputs,
                   A->getSpelling(), "-supplementary-output-file-map");
    return std::nullopt;
  }
  const StringRef supplementaryFileMapPath =
      Args.getLastArgValue(options::OPT_supplementary_output_file_map);

  unsigned BadFileDescriptorRetryCount = 0;
  if (const Arg *A = Args.getLastArg(options::OPT_bad_file_descriptor_retry_count)) {
    if (StringRef(A->getValue()).getAsInteger(10, BadFileDescriptorRetryCount)) {
      Diags.diagnose(SourceLoc(), diag::error_invalid_arg_value,
                     A->getAsString(Args), A->getValue());
      return std::nullopt;
    }
  }

  llvm::ErrorOr<std::unique_ptr<llvm::MemoryBuffer>> buffer = nullptr;
  for (unsigned I = 0; I < BadFileDescriptorRetryCount + 1; ++I) {
    buffer = FS.getBufferForFile(supplementaryFileMapPath);
    if (buffer)
      break;
    if (buffer.getError().value() != EBADF)
      break;
  }
  if (!buffer) {
    Diags.diagnose(SourceLoc(), diag::cannot_open_file,
                   supplementaryFileMapPath, buffer.getError().message());
    return std::nullopt;
  }
  llvm::Expected<OutputFileMap> OFM =
      OutputFileMap::loadFromBuffer(std::move(buffer.get()), "");
  if (auto Err = OFM.takeError()) {
    Diags.diagnose(SourceLoc(),
                   diag::error_unable_to_load_supplementary_output_file_map,
                   supplementaryFileMapPath, llvm::toString(std::move(Err)));
    return std::nullopt;
  }

  std::vector<SupplementaryOutputPaths> outputPaths;
  bool hadError = false;
  InputsAndOutputs.forEachInputProducingSupplementaryOutput(
      [&](const InputFile &input) -> bool {
        const TypeToPathMap *mapForInput =
            OFM->getOutputMapForInput(input.getFileName());
        if (!mapForInput) {
          Diags.diagnose(
              SourceLoc(),
              diag::error_missing_entry_in_supplementary_output_file_map,
              supplementaryFileMapPath, input.getFileName());
          hadError = true;
        }
        outputPaths.push_back(createFromTypeToPathMap(mapForInput));
        return false;
      });
  if (hadError)
    return std::nullopt;

  // In multi-threaded WMO mode, we need to read supplementary output paths
  // for all inputs beyond the first one (which was already processed above).
  // Entries in the map are optional, so if an input is missing, the regular
  // WMO path generation logic will handle it.
  if (!InputsAndOutputs.hasPrimaryInputs() && OutputFiles.size() > 1) {
    InputsAndOutputs.forEachInput([&](const InputFile &input) -> bool {
      // Skip the first input, which was already processed above
      if (InputsAndOutputs.firstInput().getFileName() == input.getFileName()) {
        return false;
      }

      // Check if this input has an entry in the supplementary output file map
      const TypeToPathMap *mapForInput =
          OFM->getOutputMapForInput(input.getFileName());
      if (mapForInput) {
        // Entry exists, use it
        outputPaths.push_back(createFromTypeToPathMap(mapForInput));
      }
      // If no entry exists, skip - the regular WMO logic will generate paths
      return false;
    });
  }

  return outputPaths;
}
