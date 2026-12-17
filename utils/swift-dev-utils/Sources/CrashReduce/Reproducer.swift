//===--- Reproducer.swift -------------------------------------------------===//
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

import CryptoKit
import Foundation
import System
import Subprocess
import Synchronization

/// A crasher that has been reproduced.
public struct Reproducer: Sendable {
  var signatures: KnownSignatures
  var options: Options
  var buffers: [Buffer]

  var originalPath: AbsolutePath?
  var originalID: String?
  var crashInfo: CrashInfo?
  var isStackOverflow: Bool
  var issueID: Int?

  enum InputKind: String, Sendable, Codable {
    case swift, sil
  }
  var inputKind: InputKind

  var kind: Options.Kind { options.kind }

  var primarySig: Signature {
    signatures.primary
  }

  init(_ crasher: Crasher) {
    let input = crasher.input
    let crash = crasher.crashInfo
    self.init(
      signatures: crash.signatures, options: input.options, buffers: input.buffers,
      originalID: input.id, originalPath: crasher.path, crashInfo: crash,
      isStackOverflow: crash.primary.isStackOverflow, issueID: nil,
      inputKind: .swift,
    )
  }

  init(
    signatures: KnownSignatures, options: Options, buffers: [Buffer],
    originalID: String?, originalPath: AbsolutePath?, crashInfo: CrashInfo?,
    isStackOverflow: Bool, issueID: Int?, inputKind: InputKind
  ) {
    self.signatures = signatures
    self.options = options
    self.buffers = buffers
    self.crashInfo = crashInfo
    self.isStackOverflow = isStackOverflow
    self.issueID = issueID
    self.originalID = originalID
    self.originalPath = originalPath
    self.inputKind = inputKind
  }

  static func decoding(
    _ data: Data, as kind: InputKind = .swift
  ) throws -> Self? {
    let code = try Code(decoding: data)
    guard let header = try code.reproHeader else { return nil }
    let buffers = try Buffer.makeDefault(
      code.cleanupTrivia(includingWhitespace: false)
        .split(header.splits ?? []).map {
          // fixme...
          $0.cleanupTrivia(includingWhitespace: false)
        }
    )
    var signatures = KnownSignatures(header.sig)
    for alias in header.aliases ?? [] {
      // FIXME: Dropping asserts...
      if let assert = Assertion(from: alias) {
        signatures.add(Signature(symbols: [], assertion: assert))
      } else {
        signatures.add(Signature(symbols: [alias], assertion: nil))
      }
    }
    var extraArgs = header.extraArgs ?? []
    if let languageMode = header.languageMode {
      extraArgs += ["-language-mode", "\(languageMode)"]
    }
    return Self(
      signatures: signatures,
      options: .init(
        kind: header.kind ?? .typecheck,
        isDeterministic: header.isDeterministic ?? true,
        useGuardMalloc: header.useGuardMalloc ?? false,
        useSourceOrderCompletion: header.useSourceOrderCompletion ?? false,
        withSolverLimits: header.solverLimits ?? false,
        noSDK: header.noSDK ?? false,
        noObjCInterop: header.noObjCInterop ?? false,
        diagnosticStyle: header.diagnosticStyle,
        frontendArgs: header.frontendArgs?.map { .value($0) } ?? [],
        extraArgs: extraArgs.map { .value($0) }
      ),
      buffers: buffers,
      originalID: header.original,
      originalPath: nil,
      crashInfo: nil,
      isStackOverflow: header.stackOverflow ?? false,
      issueID: header.issueID,
      inputKind: kind
    )
  }

  private func getTestCaseRequirements() -> String {
    struct TestCaseRequirement: RawRepresentable, Hashable {
      var rawValue: String
      init(rawValue: String) { self.rawValue = rawValue }
      init(_ rawValue: String) { self.rawValue = rawValue }

      static let macOS = Self("OS=macosx")
      static let targetSameAsHost = Self("target-same-as-host")
      static let noAsan = Self("no_asan")
      static let objcInterop = Self("objc_interop")
      static let swiftParser = Self("swift_swift_parser")

      static func feature(_ name: String) -> Self {
        Self("swift_feature_\(name)")
      }
    }
    var requirements: Set<TestCaseRequirement> = []
    if options.useGuardMalloc {
      requirements.formUnion([.macOS, .targetSameAsHost, .noAsan])
    }
    if buffers.contains(where: \.code.hasImport) {
      requirements.insert(.macOS)
    }
    if buffers.contains(where: \.code.hasObjC) && !options.noObjCInterop {
      requirements.insert(.objcInterop)
    }
    if signatures.sigs.contains(where: { $0.symbol?.hasPrefix("$s") ?? false }) {
      requirements.insert(.swiftParser)
    }
    for feature in features {
      requirements.insert(.feature(feature))
    }
    var result = requirements.map(\.rawValue).sorted().map {
      "// REQUIRES: \($0)"
    }
    if !options.isDeterministic {
      // This isn't a real lit feature, this effectively just disables the test
      // until it can be investigated.
      result.append("// REQUIRES: non_deterministic_crasher")
    }
    if result.isEmpty {
      return ""
    }
    return "\n" + result.joined(separator: "\n")
  }

  private func getTestCaseInvocation(_ inputs: [String]) -> String {
    // FIXME: We ought to factor out common logic with `getCommandInvocation`.
    var extraOpts: [String] = []
    if options.noSDK {
      extraOpts.append("-sdk %t")
    }
    if options.noObjCInterop {
      extraOpts.append("-disable-objc-interop")
    }
    if options.withSolverLimits {
      extraOpts.append(options.solverLimitArgs.joined(separator: " "))
    }
    if let diagnosticStyle = options.diagnosticStyle {
      extraOpts.append("-diagnostic-style=\(diagnosticStyle)")
    }
    if options.kind != .complete {
      extraOpts += options.extraArgs.flatMap(\.rawArgs)
    } else {
      extraOpts += options.getSwiftIDETestExtraArgs()
    }
    let extraOptsStr = (extraOpts.isEmpty ? "" : " ") + extraOpts.joined(separator: " ")
    let sourceOrderCompletion = options.useSourceOrderCompletion ? " -source-order-completion" : ""

    var inv = switch kind {
    case .typecheck:
      "%target-swift-frontend -typecheck\(extraOptsStr)"
    case .emitSILGen:
      "%target-swift-frontend -emit-silgen -o /dev/null\(extraOptsStr)"
    case .emitSIL:
      "%target-swift-frontend -emit-sil -o /dev/null\(extraOptsStr)"
    case .emitIRGen:
      "%target-swift-frontend -emit-irgen -o /dev/null\(extraOptsStr)"
    case .emitIR:
      "%target-swift-frontend -emit-ir -o /dev/null\(extraOptsStr)"
    case .emitObject:
      "%target-swift-frontend -emit-object -o /dev/null\(extraOptsStr)"
    case .emitModule:
      "%target-swift-frontend -emit-module -o /dev/null\(extraOptsStr)"
    case .complete:
      "%target-swift-ide-test -code-completion -batch-code-completion -skip-filecheck -code-completion-diagnostics\(extraOptsStr)\(sourceOrderCompletion) -source-filename"
    case .custom:
      "%target-swift-frontend \(options.frontendArgs.map(\.printed).joined(separator: " "))"
    }
    inv += " "
    inv += options.reorderInputs(inputs).joined(separator: " ")
    return inv
  }

  var allBuffers: String {
    if buffers.count > 1 {
      buffers.map { buffer in
        """
        //--- \(buffer.name)
        \(buffer.code.text)
        """
      }.joined(separator: "\n")
    } else {
      buffers[0].code.text
    }
  }

  var isForCxxInterop: Bool {
    options.extraArgs.contains(where: {
      $0.value?.starts(with: "-cxx-interoperability-mode") ?? false
    })
  }

  var isForAutoDiff: Bool {
    buffers.contains(where: \.code.usesAutoDiff)
  }

  var features: [String] {
    var features: [String] = []
    for case let (lhs, .value(rhs)) in zip(options.extraArgs, options.extraArgs.dropFirst())
          where lhs.value == "-enable-experimental-feature" {
      features.append(rhs)
    }
    return features
  }

  var splits: [Int] {
    var result: [Int] = []
    for buffer in buffers.dropLast() {
      result.append(buffer.code.text.utf8.count + (result.last ?? 0))
    }
    return result
  }

  func serialize() throws -> Data {
    let splits = self.splits
    let aliases = signatures.secondaries.sorted()
    let extraArgs = options.extraArgs.flatMap(\.rawArgs)
    let header = Header(
      kind: options.kind,
      isDeterministic: options.isDeterministic ? nil : false,
      signature: signatures.primary.description,
      signatureNext: signatures.primary.symbols.dropFirst().first,
      signatureAssert: signatures.primary.assertion,
      stackOverflow: isStackOverflow ? true : nil,
      aliases: aliases.isEmpty ? nil : aliases.map(\.description),
      useGuardMalloc: options.useGuardMalloc ? true : nil,
      useSourceOrderCompletion: options.useSourceOrderCompletion ? true : nil,
      solverLimits: options.withSolverLimits ? true : nil,
      noSDK: options.noSDK ? true : nil,
      noObjCInterop: options.noObjCInterop ? true : nil,
      diagnosticStyle: options.diagnosticStyle,
      issueID: issueID,
      original: originalID,
      splits: splits.isEmpty ? nil : splits,
      frontendArgs: options.frontendArgs.isEmpty ? nil
                      : options.frontendArgs.flatMap(\.rawArgs),
      extraArgs: extraArgs.isEmpty ? nil : extraArgs
    )
    let encoder = JSONEncoder()
    encoder.outputFormatting = [.sortedKeys, .withoutEscapingSlashes]
    let headerJSON = String(
      decoding: try encoder.encode(header), as: UTF8.self
    )
    let multiBuffer = buffers.count > 1
    let needsEmptyDir = options.noSDK || multiBuffer
    let emptyDir = needsEmptyDir ? "// RUN: %empty-directory(%t)\n" : ""
    let splitFile = multiBuffer ? "// RUN: split-file %s %t\n" : ""
    let env = options.useGuardMalloc ? " env DYLD_INSERT_LIBRARIES=/usr/lib/libgmalloc.dylib" : ""
    let inputs = if multiBuffer { buffers.map { "%t/\($0.name)" } } else { ["%s"] }
    let reqs = getTestCaseRequirements()
    let inv = getTestCaseInvocation(inputs)
    let issueURL = if let issueID {
      "\n// https://github.com/swiftlang/swift/issues/\(issueID)"
    } else {
      ""
    }
    let run = "// RUN:\(env) not --crash \(inv)\(reqs)"
    let contents = """
      // \(headerJSON)
      \(emptyDir)\(splitFile)\(run)\(issueURL)
      \(allBuffers)

      """
    return Data(contents.utf8)
  }
}

extension Reproducer {
  struct Options: Codable, Hashable {
    enum Kind: String, Codable, Hashable, CaseIterable {
      case typecheck
      case emitSILGen = "emit-silgen"
      case emitModule = "emit-module"
      case emitSIL = "emit-sil"
      case emitIRGen = "emit-irgen"
      case emitIR = "emit-ir"
      case emitObject = "emit-object"
      case complete
      case custom
    }
    var kind: Kind
    var isDeterministic: Bool = true
    var useGuardMalloc: Bool = false
    var useSourceOrderCompletion: Bool = false
    var withSolverLimits: Bool = false
    var noSDK: Bool = false
    var noObjCInterop: Bool = false
    var isJoined: Bool = false
    var diagnosticStyle: String?
    var primaryIdx: Int?
    var frontendArgs: [Command.Argument] = []
    var extraArgs: [Command.Argument] = []

    static var typecheck: Self { Self(kind: .typecheck) }
    static var emitSILGen: Self { Self(kind: .emitSILGen) }
    static var emitModule: Self { Self(kind: .emitModule) }
    static var emitSIL: Self { Self(kind: .emitSIL) }
    static var emitIRGen: Self { Self(kind: .emitIRGen) }
    static var emitIR: Self { Self(kind: .emitIR) }
    static var emitObject: Self { Self(kind: .emitObject) }
    static var complete: Self { Self(kind: .complete) }

    static func custom(frontendArgs: [Command.Argument]) -> Self {
      Self(kind: .custom, frontendArgs: frontendArgs)
    }
  }
  struct Header: Codable {
    var kind: Options.Kind?
    var isDeterministic: Bool?
    var signature: String
    var signatureNext: String?
    var signatureAssert: Assertion?
    var stackOverflow: Bool?
    var aliases: [String]?
    var useGuardMalloc: Bool?
    var useSourceOrderCompletion: Bool?
    var solverLimits: Bool?
    var noSDK: Bool?
    var noObjCInterop: Bool?
    var languageMode: Int?
    var diagnosticStyle: String?
    var issueID: Int?
    var original: String?
    var splits: [Int]?
    var frontendArgs: [String]?
    var extraArgs: [String]?

    var sig: Signature {
      var symbols: [String] = []
      if signature != signatureAssert?.fullMessage {
        symbols.append(signature)
      }
      if let signatureNext {
        symbols.append(signatureNext)
      }
      let result = Signature(symbols: symbols, assertion: signatureAssert)
      return result
    }
  }
}

extension Reproducer.Options {
  func withExtraArgs(_ extraArgs: [Command.Argument]) -> Self {
    var result = self
    result.extraArgs = extraArgs
    return result
  }

  func reorderInputs(_ inputs: [String]) -> [String] {
    var result: [String] = []
    if let primaryIdx {
      result.append(inputs[primaryIdx])
    }
    for (idx, input) in inputs.enumerated() where idx != primaryIdx {
      result.append(input)
    }
    return result
  }

  func executablePath(for toolchain: Toolchain) -> AbsolutePath {
    switch kind {
    case .typecheck, .emitSILGen, .emitSIL, .emitIRGen, .emitIR, .emitObject,
        .emitModule, .custom:
      toolchain.swiftPath
    case .complete:
      toolchain.swiftIDETestPath
    }
  }

  fileprivate var solverLimitArgs: [String] {
    // FIXME: This is really something that should be included in the fuzzer
    // JSON blob.
    [
      "-solver-trail-threshold=100000",
      "-solver-scope-threshold=100000",
      "-solver-memory-threshold=10000000",
    ]
  }

  func getSwiftIDETestExtraArgs() -> [String] {
    var args: [String] = []
    // swift-ide-test currently only supports a limited set of frontend arguments
    if extraArgs.contains(where: { $0.value == "-cxx-interoperability-mode=default" }) {
      args += ["-cxx-interoperability-mode", "default"]
    }
    if let idx = extraArgs.firstIndex(where: { $0.value == "-language-mode" }),
        idx + 1 < extraArgs.count  {
      args += ["-swift-version"] + extraArgs[idx + 1].rawArgs
    }
    return args
  }

  func getCommandInvocation(
    for inputs: [AbsolutePath], with toolchain: Toolchain
  ) -> Subprocess.Configuration {
    var env: [Environment.Key: String] = [:]
    if useGuardMalloc {
      env["DYLD_INSERT_LIBRARIES"] = "/usr/lib/libgmalloc.dylib"
    }
    let exec = executablePath(for: toolchain)
    var args: [String] = []
    switch kind {
    case .typecheck:
      args += ["-frontend", "-typecheck"]
    case .emitSILGen:
      args += ["-frontend", "-emit-silgen", "-o", "/dev/null"]
    case .emitSIL:
      args += ["-frontend", "-emit-sil", "-o", "/dev/null"]
    case .emitIRGen:
      args += ["-frontend", "-emit-irgen", "-o", "/dev/null"]
    case .emitIR:
      args += ["-frontend", "-emit-ir", "-o", "/dev/null"]
    case .emitObject:
      args += ["-frontend", "-emit-object", "-o", "/dev/null"]
    case .emitModule:
      args += ["-frontend", "-emit-module", "-o", "/dev/null"]
    case .complete:
      args += [
        "--code-completion", "-batch-code-completion", "-skip-filecheck",
        "-code-completion-diagnostics"
      ]
      args += getSwiftIDETestExtraArgs()
      args.append("-source-filename")
    case .custom:
      args.append("-frontend")
      args += frontendArgs.flatMap(\.rawArgs)
    }
    if kind != .complete {
      args += extraArgs.flatMap(\.rawArgs)
    }
    args += reorderInputs(inputs.map(\.rawPath))
    if useSourceOrderCompletion {
      args.append("-source-order-completion")
    }
    if withSolverLimits {
      args += solverLimitArgs
    }
    if !noSDK {
      args += ["-sdk", toolchain.sdkPath.rawPath]
    }
    if noObjCInterop {
      args.append("-disable-objc-interop")
    }
    if let diagnosticStyle {
      args.append("-diagnostic-style=\(diagnosticStyle)")
    }
    return Subprocess.Configuration(
      .path(exec.storage), arguments: .init(args),
      environment: .custom(env)
    )
  }
}

extension Code {
  // Find the JSON header in leading comments.
  fileprivate var reproHeader: Reproducer.Header? {
    get throws {
      var text = text
      return try text.withUTF8 { bytes in
        var scanner = ByteScanner(bytes)
        func takeCommentLine() -> UnsafeRawBufferPointer? {
          scanner.skip(while: \.isNewline)
          guard scanner.tryEat(utf8: "//") else { return nil }
          scanner.skip(while: \.isSpaceOrTab)
          return scanner.eat(while: { !$0.isNewline }) ??
            .init(start: nil, count: 0)
        }
        while let headerBytes = takeCommentLine() {
          if headerBytes.first == UInt8(ascii: "{") {
            return try JSONDecoder().decode(
              Reproducer.Header.self, from: Data(headerBytes)
            )
          }
        }
        return nil
      }
    }
  }
}

/// A wrapper around Reproducer for a specific reproducer test case on disk.
final class ReproducerFile {
  var path: AbsolutePath {
    didSet {
      guard path != oldValue else { return }
      do {
        if oldValue.exists {
          if path.exists {
            try FileManager.default.removeItem(atPath: path.rawPath)
          }
          try FileManager.default.moveItem(
            at: URL(filePath: oldValue.storage)!,
            to: URL(filePath: path.storage)!
          )
        }
      } catch {
        log.error("\(error)")
      }
    }
  }
  var reproducer: Reproducer

  private static func computeFileHashPrefix(
    from repro: Reproducer, length: Int
  ) -> String {
    var data = Data()
    for buffer in repro.buffers {
      data.append(Data(buffer.code.text.utf8))
      data.append(UInt8(ascii: "\n"))
    }
    let hash = SHA256.hash(data: data)
    var str = ""
    hash.withUnsafeBytes { bytes in
      for byte in bytes.prefix(length) {
        str += String(format: "%02hhx", byte)
      }
    }
    return str
  }

  private static func symbolNameForFile(for repro: Reproducer) -> String? {
    guard let sym = repro.primarySig.short?.symbol,
          sym.allSatisfy({ $0.isLetter || $0.isNumber || $0 == ":" }) else {
      return nil
    }
    let components = sym.split(separator: "::")
    return components.suffix(2).joined(separator: "-")
  }

  private static func computeDefaultFileName(from repro: Reproducer) -> String {
    let prefix = if let prefix = Self.symbolNameForFile(for: repro) {
      "\(prefix)-"
    } else {
      ""
    }
    let suffix = computeFileHashPrefix(
      from: repro, length: prefix.isEmpty ? 8 : 3
    )
    return "\(prefix)\(suffix).\(repro.inputKind.rawValue)"
  }

  init(in directory: AbsolutePath, reproducer: Reproducer) {
    self.path = directory.appending(Self.computeDefaultFileName(from: reproducer))
    self.reproducer = reproducer
  }

  init(path: AbsolutePath, reproducer: Reproducer) {
    self.path = path
    self.reproducer = reproducer
  }

  init?(from path: AbsolutePath) throws {
    guard let reproducer = try Reproducer.decoding(
      path.read(), as: path.hasExtension(.sil) ? .sil : .swift
    ) else {
      return nil
    }
    self.path = path
    self.reproducer = reproducer
  }

  func checkFilename(outputDir: OutputDir, warn: Bool) throws {
    if case let defaultFileName = Self.computeDefaultFileName(from: reproducer),
       defaultFileName != path.fileName {
      if warn {
        log.warning("""
          '\(path.fileName)' does not have expected name, \
          expected '\(defaultFileName)'
          """)
      }
      path = path.parentDir!.appending(defaultFileName)
    }
    if case let newOutputDir = outputDir.outputDir(for: reproducer),
       newOutputDir != path.parentDir {
      if warn {
        log.warning("""
          '\(path.fileName)' is not categorized correctly, \
          expected '\(newOutputDir.fileName)'
          """)
      }
      try newOutputDir.makeDir()
      path = newOutputDir.appending(path.fileName)
    }
  }

  func write() throws {
    log.info("writing \(path)")
    try path.write(reproducer.serialize())
  }
}

extension ReproducerFile: CustomStringConvertible {
  var description: String {
    "\(reproducer.signatures) | \(path.fileName)"
  }
}

struct ReproducerError: Error, CustomStringConvertible {
  var message: String
  init(_ message: String) {
    self.message = message
  }
  var description: String {
    message
  }
}

extension Reproducer.Options: CustomStringConvertible {
  var description: String {
    var components = [kind.rawValue]
    if !isDeterministic {
      components.append("non-determ")
    }
    if useGuardMalloc {
      components.append("guard-malloc")
    }
    if useSourceOrderCompletion {
      components.append("source-order")
    }
    if noSDK {
      components.append("no-sdk")
    }
    if noObjCInterop {
      components.append("no-objc")
    }
    if isJoined {
      components.append("joined")
    }
    if withSolverLimits {
      components.append("solver-limits")
    }
    if let primaryIdx {
      components.append("primary=\(primaryIdx)")
    }
    return components.joined(separator: ", ")
  }
}
