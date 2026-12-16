//===--- CompilerBuildConfiguration.swift ---------------------------------===//
//
// This source file is part of the Swift.org open source project
//
// Copyright (c) 2022-2025 Apple Inc. and the Swift project authors
// Licensed under Apache License v2.0 with Runtime Library Exception
//
// See https://swift.org/LICENSE.txt for license information
// See https://swift.org/CONTRIBUTORS.txt for the list of Swift project authors
//
//===----------------------------------------------------------------------===//

import BasicBridging
import ASTBridging
import swiftBasicSwift
import SwiftDiagnostics
@_spi(Compiler) import SwiftIfConfig
@_spi(ExperimentalLanguageFeatures) import SwiftParser
@_spi(ExperimentalLanguageFeatures) import SwiftSyntax

extension BridgedASTContext {
  private var staticBuildConfigurationStorage: UnsafeMutablePointer<StaticBuildConfigurationStorage> {
    staticBuildConfigurationPtr.assumingMemoryBound(
      to: StaticBuildConfigurationStorage.self
    )
  }

  /// Retrieve the (cached) static build configuration for this ASTContext.
  public var staticBuildConfiguration: StaticBuildConfiguration {
    staticBuildConfigurationStorage.pointee.configuration
  }

  /// Retrieve the (cached) JSON representation of the static build
  /// configuration for this ASTContext.
  public var staticBuildConfigurationJSON: String {
    get throws {
      try staticBuildConfigurationStorage.pointee.json()
    }
  }
}

/// Distinguishes the canonical, parser-driven evaluation of `#if canImport`
/// from the side-effect-free queries performed by later analyses.
enum CanImportMode {
  /// Run the live module-loader query, emit any
  /// `cannot_find_module_version` diagnostics, and record the result in
  /// `ASTContext::CanImportModuleVersions`.
  case driving

  /// Side-effect-free queries: answer from the module loaders without
  /// emitting diagnostics or mutating the version cache. Use for any analysis
  /// that re-derives `#if` activity after the canonical drive has run.
  case analyzing
}

/// A build configuration that uses the compiler's ASTContext to answer
/// queries.
struct CompilerBuildConfiguration: BuildConfiguration {
  let ctx: BridgedASTContext
  let staticBuildConfiguration: StaticBuildConfiguration
  let sourceBuffer: UnsafeBufferPointer<UInt8>

  /// Selects whether `canImport(...)` performs the canonical, diagnostic-
  /// emitting query or a side-effect-free query. Defaults to
  /// `.analyzing` so that only the explicitly-marked effectful drive sites
  /// emit `canImport` diagnostics; every other walk re-derives `#if` activity
  /// without duplicating them.
  let canImportMode: CanImportMode

  init(
    ctx: BridgedASTContext,
    sourceBuffer: UnsafeBufferPointer<UInt8>,
    canImportMode: CanImportMode = .analyzing
  ) {
    self.ctx = ctx
    self.staticBuildConfiguration = ctx.staticBuildConfiguration
    self.sourceBuffer = sourceBuffer
    self.canImportMode = canImportMode
  }

  func isCustomConditionSet(name: String) -> Bool {
    staticBuildConfiguration.isCustomConditionSet(name: name)
  }
  
  func hasFeature(name: String) -> Bool {
    staticBuildConfiguration.hasFeature(name: name)
  }
  
  func hasAttribute(name: String) -> Bool {
    staticBuildConfiguration.hasAttribute(name: name)
  }
  
  func canImport(
    importPath: [(TokenSyntax, String)],
    version: CanImportVersion
  ) throws -> Bool {
    var importPathStr = importPath.map { $0.1 }.joined(separator: ".")

    var versionComponents: [Int]
    let cVersionKind: BridgedCanImportVersion
    switch version {
    case .unversioned:
      cVersionKind = .CanImportUnversioned
      versionComponents = []

    case .version(let versionTuple):
      cVersionKind = .CanImportVersion
      versionComponents = versionTuple.components

    case .underlyingVersion(let versionTuple):
      cVersionKind = .CanImportUnderlyingVersion
      versionComponents = versionTuple.components
    }

    return importPathStr.withBridgedString { bridgedImportPathStr in
      versionComponents.withUnsafeBufferPointer { versionComponentsBuf in
        switch canImportMode {
        case .analyzing:
          return ctx.testCanImport(
            importPath: bridgedImportPathStr,
            versionKind: cVersionKind,
            versionComponents: versionComponentsBuf.baseAddress,
            numVersionComponents: versionComponentsBuf.count
          )
        case .driving:
          return ctx.canImport(
            importPath: bridgedImportPathStr,
            location: SourceLoc(
              at: importPath.first!.0.position,
              in: sourceBuffer
            ),
            versionKind: cVersionKind,
            versionComponents: versionComponentsBuf.baseAddress,
            numVersionComponents: versionComponentsBuf.count
          )
        }
      }
    }
  }
  
  func isActiveTargetOS(name: String) -> Bool {
    staticBuildConfiguration.isActiveTargetOS(name: name)
  }
  
  func isActiveTargetArchitecture(name: String) -> Bool {
    staticBuildConfiguration.isActiveTargetArchitecture(name: name)
  }
  
  func isActiveTargetEnvironment(name: String) -> Bool {
    staticBuildConfiguration.isActiveTargetEnvironment(name: name)
  }
  
  func isActiveTargetRuntime(name: String) throws -> Bool {
    // Complain if the provided runtime isn't one of the known values.
    switch name {
    case "_Native", "_ObjC", "_multithreaded": break
    default: throw IfConfigError.unexpectedRuntimeCondition
    }

    return staticBuildConfiguration.isActiveTargetRuntime(name: name)
  }

  func isActiveTargetPointerAuthentication(name: String) -> Bool {
    staticBuildConfiguration.isActiveTargetPointerAuthentication(name: name)
  }
  
  var targetPointerBitWidth: Int {
    staticBuildConfiguration.targetPointerBitWidth
  }

  func isActiveTargetObjectFormat(name: String) throws -> Bool {
    staticBuildConfiguration.isActiveTargetObjectFormat(name: name)
  }

  var targetAtomicBitWidths: [Int] {
    staticBuildConfiguration.targetAtomicBitWidths
  }

  var endianness: Endianness {
    staticBuildConfiguration.endianness
  }

  var languageVersion: VersionTuple {
    staticBuildConfiguration.languageVersion
  }

  var compilerVersion: VersionTuple {
    staticBuildConfiguration.compilerVersion
  }

  var deploymentTargetVersion: VersionTuple? {
    staticBuildConfiguration.deploymentTargetVersion
  }

  func isDeploymentTargetAtLeast(platform: String, version: VersionTuple) -> Bool {
    var components = version.components
    while components.count > 5 && components.last == 0 {
      components.removeLast()
    }
    if components.count > 5 {
      guard let deploymentTargetVersion else { return false }
      return deploymentTargetVersion >= version
    }

    var platformText = platform
    var versionText = VersionTuple(components: components).description
    return platformText.withBridgedString { bridgedPlatform in
      versionText.withBridgedString { bridgedVersion in
        ctx.isDeploymentTargetAtLeast(
          platform: bridgedPlatform, version: bridgedVersion)
      }
    }
  }
}

enum IfConfigError: Error, CustomStringConvertible {
  case unexpectedRuntimeCondition

  var description: String {
    switch self {
      case .unexpectedRuntimeCondition:
        return "unexpected argument for the '_runtime' condition; expected '_Native' or '_ObjC'"
    }
  }
}

extension ExportedSourceFile {
  /// Return the configured regions for this source file.
  mutating func configuredRegions(astContext: BridgedASTContext) -> ConfiguredRegions {
    if let _configuredRegions {
      return _configuredRegions
    }

    // Compute the regions in `.analyzing` mode: the parser's primary
    // `EvaluateIfConditionRequest` path is the canonical `canImport` drive
    // that emits diagnostics and populates `CanImportModuleVersions`, so this
    // secondary walk must not duplicate those effects.
    let configuration = CompilerBuildConfiguration(
      ctx: astContext,
      sourceBuffer: buffer,
      canImportMode: .analyzing
    )

    let regions = syntax.configuredRegions(in: configuration)
    _configuredRegions = regions
    return regions
  }

  /// Perform the canonical evaluation of this file's `#if` directives for
  /// ASTGen mode, where the C++ parser's `EvaluateIfConditionRequest`
  /// never runs and would otherwise be the site that emits `canImport`
  /// diagnostics and populates `CanImportModuleVersions`.
  mutating func evaluateConfiguredRegionsForDiagnostics(astContext: BridgedASTContext) {
    guard _configuredRegions == nil else {
      return
    }

    _configuredRegions = syntax.configuredRegions(
      in: CompilerBuildConfiguration(
        ctx: astContext, sourceBuffer: buffer, canImportMode: .driving))
  }
}

/// In ASTGen-only mode, perform the canonical `#if` evaluation for this source
/// file, emitting `canImport` diagnostics and populating the version cache
/// exactly once, before any analysis path consumes the configured-regions
/// cache.
@_cdecl("swift_ASTGen_evaluateConfiguredRegionsForDiagnostics")
public func evaluateConfiguredRegionsForDiagnostics(
  astContext: BridgedASTContext,
  sourceFilePtr: UnsafeMutableRawPointer
) {
  let sourceFilePtr = sourceFilePtr.bindMemory(to: ExportedSourceFile.self, capacity: 1)
  sourceFilePtr.pointee.evaluateConfiguredRegionsForDiagnostics(astContext: astContext)
}

/// Extract the #if clause range information for the given source file.
@_cdecl("swift_ASTGen_configuredRegions")
public func configuredRegions(
  astContext: BridgedASTContext,
  sourceFilePtr: UnsafeMutableRawPointer,
  cRegionsOut: UnsafeMutablePointer<UnsafeMutablePointer<BridgedIfConfigClauseRangeInfo>?>
) -> Int {
  let sourceFilePtr = sourceFilePtr.bindMemory(to: ExportedSourceFile.self, capacity: 1)
  let regions = sourceFilePtr.pointee.configuredRegions(astContext: astContext)

  var cRegions: [BridgedIfConfigClauseRangeInfo] = []

  // Keep track of the enclosing #ifs so that we can emit an "#endif" directive
  // right before moving on to the next #if (and at the end).
  var ifConfigStack: [IfConfigDeclSyntax] = []

  /// Emit the #endif location for the given #if declaration.
  func flushSingleIfConfig(_ topIfConfigDecl: IfConfigDeclSyntax) {
    cRegions.append(
      .init(
        directiveLoc: sourceFilePtr.pointee.sourceLoc(
          at: topIfConfigDecl.poundEndif.positionAfterSkippingLeadingTrivia
        ),
        bodyLoc: sourceFilePtr.pointee.sourceLoc(
          at: topIfConfigDecl.poundEndif.endPosition
        ),
        endLoc: sourceFilePtr.pointee.sourceLoc(
          at: topIfConfigDecl.poundEndif.endPosition
        ),
        kind: .IfConfigEnd
      )
    )
  }

  /// Push a new #if declaration into the stack so that we'll insert #endifs
  /// in the right places.
  func pushIfConfig(_ currentIfConfigDecl: IfConfigDeclSyntax) {
    // Go through the current stack of #if declarations.
    while let topIfConfig = ifConfigStack.last {
      // If the top of the stack is the same as this #if, we're done.
      if topIfConfig == currentIfConfigDecl {
        return
      }

      // If the top of the stack is not an ancestor of this #if, flush it
      // and keep going.
      if !topIfConfig.isAncestor(of: currentIfConfigDecl) {
        flushSingleIfConfig(topIfConfig)
        ifConfigStack.removeLast()
        continue
      }

      break
    }

    // Add this #if to the stack.
    ifConfigStack.append(currentIfConfigDecl)
  }

  // The most recent inactive clause. Clauses inside it aren't evaluated, so they aren't recorded, but
  // `ConfiguredRegions` reports the unparsed ones among them, e.g. a nested `#if compiler(...)`.
  var lastInactiveClause: IfConfigClauseSyntax? = nil

  // Translate all of the configured regions.
  for (ifConfig, state) in regions {
    if let lastInactiveClause, lastInactiveClause.isAncestor(of: ifConfig) {
      continue
    }
    if state != .active {
      lastInactiveClause = ifConfig
    }

    // Note that we're handling an #if now.
    if let currentIfConfigDecl = ifConfig.parent?.parent?.as(IfConfigDeclSyntax.self) {
      pushIfConfig(currentIfConfigDecl)
    }

    let kind: BridgedIfConfigClauseKind
    switch state {
    case .active: kind = .IfConfigActive
    case .inactive, .unparsed: kind = .IfConfigInactive
    }

    let bodyLoc: AbsolutePosition
    if let elements = ifConfig.elements {
      bodyLoc = elements.position
    } else if let condition = ifConfig.condition {
      bodyLoc = condition.endPosition
    } else {
      bodyLoc = ifConfig.endPosition
    }

    let endLoc: AbsolutePosition
    if let nextToken = ifConfig.nextToken(viewMode: .sourceAccurate) {
      endLoc = nextToken.positionAfterSkippingLeadingTrivia
    } else {
      endLoc = ifConfig.endPosition
    }

    cRegions.append(
      .init(
        directiveLoc: sourceFilePtr.pointee.sourceLoc(
          at: ifConfig.poundKeyword.positionAfterSkippingLeadingTrivia
        ),
        bodyLoc: sourceFilePtr.pointee.sourceLoc(at: bodyLoc),
        endLoc: sourceFilePtr.pointee.sourceLoc(at: endLoc),
        kind: kind
      )
    )
  }

  // Flush the remaining #ifs.
  while let topIfConfig = ifConfigStack.popLast() {
    flushSingleIfConfig(topIfConfig)
  }

  let cRegionsBuf: UnsafeMutableBufferPointer<BridgedIfConfigClauseRangeInfo> =
    .allocate(capacity: cRegions.count)
  _ = cRegionsBuf.initialize(from: cRegions)
  cRegionsOut.pointee = cRegionsBuf.baseAddress
  return cRegionsBuf.count
}

extension SyntaxProtocol {
  /// Determine whether this node is an ancestor of the given `other` node.
  func isAncestor(of other: some SyntaxProtocol) -> Bool {
    var other = Syntax(other)
    let selfSyntax = Syntax(self)
    while let otherParent = other.parent {
      if otherParent == selfSyntax {
        return true
      }

      other = otherParent
    }

    return false
  }
}

@_cdecl("swift_ASTGen_freeConfiguredRegions")
public func freeConfiguredRegions(
  regions: UnsafeMutablePointer<BridgedIfConfigClauseRangeInfo>?,
  numRegions: Int
) {
  UnsafeMutableBufferPointer(start: regions, count: numRegions).deallocate()
}

/// Cache used when checking for inactive code that might contain a reference
/// to specific names.
private struct InactiveCodeContainsReferenceCache {
  let syntax: SourceFileSyntax
  let configuredRegions: ConfiguredRegions
}

/// Search in inactive/unparsed code to look for evidence that something that
/// looks unused is actually used in some configurations.
private enum InactiveCodeChecker {
  case name(String)
  case tryOrThrow

  /// Search for the kind of entity in the given syntax node.
  func search(syntax: SourceFileSyntax, configuredRegions: ConfiguredRegions) -> Bool {
    // If there are no regions, everything is active. This is the common case.
    if configuredRegions.isEmpty {
      return false
    }

    for token in syntax.tokens(viewMode: .sourceAccurate) {
      // Match what we're looking for, and continue iterating if it doesn't
      // match.
      switch self {
      case .name(let name):
        if let identifier = token.identifier, identifier.name == name {
          break
        }

        if case .keyword = token.tokenKind, token.text == name {
          break
        }

        continue

      case .tryOrThrow:
        guard let keywordKind = token.keywordKind,
              keywordKind == .try || keywordKind == .throw else {
          continue
        }

        break
      }

      // We matched what we were looking for, now check whether it is in an
      // inactive or unparsed region.
      if configuredRegions.isActive(token) != .active {
        // Found it in a non-active region.
        return true
      }
    }

    return false
  }
}

/// Determine whether the inactive code within the given search range
/// contains a token referring to the given name.
@_cdecl("swift_ASTGen_inactiveCodeContainsReference")
public func inactiveCodeContainsReference(
  astContext: BridgedASTContext,
  sourceFileBuffer: BridgedStringRef,
  searchRange: BridgedStringRef,
  bridgedName: BridgedStringRef,
  untypedCachePtr: UnsafeMutablePointer<UnsafeMutableRawPointer?>
) -> Bool {
  let syntax: SourceFileSyntax
  let configuredRegions: ConfiguredRegions
  if let untypedCachePtr = untypedCachePtr.pointee {
    // Use the cache.
    let cache = untypedCachePtr.assumingMemoryBound(to: InactiveCodeContainsReferenceCache.self)
    syntax = cache.pointee.syntax
    configuredRegions = cache.pointee.configuredRegions
  } else {
    // Parse the region.

    // FIXME: Use 'ExportedSourceFile' when C++ parser is replaced.
    let searchRangeBuffer = UnsafeBufferPointer<UInt8>(start: searchRange.data, count: searchRange.count)
    syntax = Parser.parse(source: searchRangeBuffer)

    // Compute the configured regions within the search range. This runs during
    // diagnostics, after the canonical `canImport` drive, so use `.analyzing`
    // to re-derive `#if` activity without re-emitting `canImport` diagnostics.
    let configuration = CompilerBuildConfiguration(
      ctx: astContext,
      sourceBuffer: searchRangeBuffer,
      canImportMode: .analyzing
    )
    configuredRegions = syntax.configuredRegions(in: configuration)

    let cache = UnsafeMutablePointer<InactiveCodeContainsReferenceCache>.allocate(capacity: 1)
    cache.initialize(to: .init(syntax: syntax, configuredRegions: configuredRegions))

    untypedCachePtr.pointee = .init(cache)
  }

  return InactiveCodeChecker.name(String(bridged: bridgedName))
    .search(syntax: syntax, configuredRegions: configuredRegions)
}

@_cdecl("swift_ASTGen_inactiveCodeContainsTryOrThrow")
public func inactiveCodeContainsTryOrThrow(
  astContext: BridgedASTContext,
  sourceFileBuffer: BridgedStringRef,
  searchRange: BridgedStringRef
) -> Bool {
  // Parse the region.

  // FIXME: Use 'ExportedSourceFile' when C++ parser is replaced.
  let searchRangeBuffer = UnsafeBufferPointer<UInt8>(start: searchRange.data, count: searchRange.count)
  let syntax = Parser.parse(source: searchRangeBuffer)

  // Compute the configured regions within the search range. This runs during
  // diagnostics, after the canonical `canImport` drive, so use `.analyzing`
  // to re-derive `#if` activity without re-emitting `canImport` diagnostics.
  let configuration = CompilerBuildConfiguration(
    ctx: astContext,
    sourceBuffer: searchRangeBuffer,
    canImportMode: .analyzing
  )
  let configuredRegions = syntax.configuredRegions(in: configuration)

  return InactiveCodeChecker.tryOrThrow
    .search(syntax: syntax, configuredRegions: configuredRegions)
}

@_cdecl("swift_ASTGen_freeInactiveCodeContainsReferenceCache")
public func freeInactiveCodeContainsReferenceCache(pointer: UnsafeMutableRawPointer?) {
  guard let pointer else {
    return
  }

  let cache = pointer.assumingMemoryBound(to: InactiveCodeContainsReferenceCache.self)
  cache.deinitialize(count: 1)
  cache.deallocate()
}

/// Evaluate the #if condition at ifClauseLocationPtr.
@_cdecl("swift_ASTGen_evaluatePoundIfCondition")
public func evaluatePoundIfCondition(
  astContext: BridgedASTContext,
  diagEnginePtr: UnsafeMutableRawPointer,
  sourceFileBuffer: BridgedStringRef,
  ifConditionText: BridgedStringRef,
  shouldEvaluate: Bool
) -> Int {
  // Retrieve the #if condition that we're evaluating here.
  // FIXME: Use 'ExportedSourceFile' when C++ parser is replaced.
  let textBuffer = UnsafeBufferPointer<UInt8>(start: ifConditionText.data, count: ifConditionText.count)
  var parser = Parser(textBuffer)
  let conditionExpr = ExprSyntax.parseIfConfigCondition(from: &parser)

  let isActive: Bool
  let syntaxErrorsAllowed: Bool
  let diagnostics: [Diagnostic]
  if shouldEvaluate {
    // Evaluate the condition against the compiler's build configuration. This
    // is the C++ parser's canonical per-`#if` evaluation, so it drives the
    // `canImport` query: emitting diagnostics and populating the version cache.
    let configuration = CompilerBuildConfiguration(
      ctx: astContext,
      sourceBuffer: textBuffer,
      canImportMode: .driving
    )

    let state: IfConfigRegionState
    (state, syntaxErrorsAllowed, diagnostics) = IfConfigRegionState.evaluating(conditionExpr, in: configuration)
    isActive = (state == .active)
  } else {
    // Don't evaluate the condition, because we know it's inactive. Determine
    // whether syntax errors are permitted within this region according to the
    // condition.
    isActive = false
    (syntaxErrorsAllowed, diagnostics) = IfConfigClauseSyntax.syntaxErrorsAllowed(conditionExpr)
  }

  // Render the diagnostics.
  for diagnostic in diagnostics {
    emitDiagnostic(
      diagnosticEngine: BridgedDiagnosticEngine(raw: diagEnginePtr),
      sourceFileBuffer: UnsafeBufferPointer(start: sourceFileBuffer.data, count: sourceFileBuffer.count),
      sourceFileBufferOffset: ifConditionText.data! - sourceFileBuffer.data!,
      diagnostic: diagnostic,
      diagnosticSeverity: diagnostic.diagMessage.severity
    )
  }

  return (isActive ? 0x1 : 0) | (syntaxErrorsAllowed ? 0x2 : 0)
}

@_cdecl("swift_ASTGen_extractInlinableText")
public func extractInlinableText(
  astContext: BridgedASTContext,
  sourceText: BridgedStringRef
) -> BridgedStringRef {
  let textBuffer = UnsafeBufferPointer<UInt8>(start: sourceText.data, count: sourceText.count)
  var parser = Parser(
    textBuffer,
    swiftVersion: Parser.SwiftVersion(from: astContext),
    languageFeatures: Parser.LanguageFeatures(from: astContext)
  )
  let syntax = SourceFileSyntax.parse(from: &parser)

  let configuration = CompilerBuildConfiguration(
    ctx: astContext,
    sourceBuffer: textBuffer
  )

  // Remove any inactive #if regions.
  let syntaxWithoutInactive = syntax.removingInactive(
    in: configuration,
    retainFeatureCheckIfConfigs: true
  ).result

  // Remove "unsafe" expressions.
  let inlineableSyntax = syntaxWithoutInactive.withoutUnsafeExpressions

  // Remove comments and return the result.
  return allocateBridgedString(inlineableSyntax.descriptionWithoutCommentsAndSourceLocations)
}

/// Used by withoutUnsafeExpressions to remove "unsafe" expressions from
/// a syntax tree.
fileprivate class RemoveUnsafeExprSyntaxRewriter: SyntaxRewriter {
  override func visit(_ node: UnsafeExprSyntax) -> ExprSyntax {
    let rewritten = super.visit(node).cast(UnsafeExprSyntax.self)
    return rewritten.expression.with(\.leadingTrivia, node.leadingTrivia)
  }

  override func visit(_ node: ForStmtSyntax) -> StmtSyntax {
    let rewritten = super.visit(node).cast(ForStmtSyntax.self)
    return StmtSyntax(rewritten.with(\.unsafeKeyword, nil))
  }
}

extension SyntaxProtocol {
  /// Return a new syntax tree with all "unsafe" expressions removed.
  var withoutUnsafeExpressions: Syntax {
    RemoveUnsafeExprSyntaxRewriter().rewrite(self)
  }
}
