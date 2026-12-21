//===--- MutationTesterCommand.swift - Mutation testing of optimizations --===//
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

public import ArgumentParser
import Foundation
import MutationTester

extension MutationKind: ExpressibleByArgument {}

@main
struct MutationTesterCommand: ParsableCommand {
  static let configuration = CommandConfiguration(
    commandName: "mutation-tester",
    abstract: "Finds bugs in optimizer sources which are not caught by any lit test.",
    discussion: """
      Introduces bugs (mutations) into source files of the SIL or Optimizer modules in \
      SwiftCompilerSources and \
      checks if the lit tests detect them. All possible mutations of the source files are tested.
      A mutation which is not detected by any test "survives" and is reported.

      The compiler is built only once: each mutation is inserted into the source as a conditional \
      `(mutationTest() == <id> ? <mutated> : <original>)`, which is enabled with the \
      `-mutation-test=<id>` compiler option (passed to the tools via `lit --param mutation_test=<id>`).

      The files to mutate and the tests can be specified with --file and --test. With --pass the \
      tool finds the source files which register the pass and the tests in test/SILOptimizer which \
      run the pass (i.e. contain `RUN: ... -<pass-name>`).

      The source files are always restored to their original content, and at the end swift-frontend \
      is rebuilt from the original sources.
      """)

  @Option(name: .customLong("pass"),
          help: "The name of an optimization pass, e.g. 'copy-sinking'. Mutates the source files of the pass and runs its tests.")
  var passName: String?

  @Option(name: .customLong("file"), parsing: .singleValue,
          help: """
            A source file to mutate. Can be specified multiple times. Relative paths are resolved against the \
            current directory, the swift directory, the SwiftCompilerSources/Sources directory or the Optimizer \
            directory.
            """)
  var files: [String] = []

  @Option(name: .customLong("test"), parsing: .singleValue,
          help: """
            A lit test file or directory to run. Can be specified multiple times. Relative paths are resolved \
            against the current directory or the swift 'test' directory. Use a 'test/' or 'validation-test/' prefix \
            to specify the test suite, e.g. 'validation-test/SILOptimizer/x.swift'.
            """)
  var tests: [String] = []

  @Option(name: .customLong("build-dir"),
          help: """
            The swift build directory, e.g. 'build/Ninja-ReleaseAssert+stdlib-Release/swift-macosx-arm64'. \
            The swift source directory is the source directory of this build directory. \
            Default: the current directory.
            """)
  var buildDir: String = "."

  @Option(name: .customLong("kind"), parsing: .singleValue,
          help: "Only apply these kinds of mutations: \(MutationKind.allCases.map(\.rawValue).joined(separator: ", ")).")
  var kinds: [MutationKind] = []

  @Option(name: .customLong("mutation"), parsing: .singleValue,
          help: "Only test the mutation with this id (as shown by --list). Can be specified multiple times.")
  var selectedMutations: [Int] = []

  @Option(help: "Only mutate lines in this range, e.g. '100-200'. Useful to test a single function.")
  var lines: String?

  @Flag(help: "With --pass: also use Swift tests (*.swift) and not only SIL tests (*.sil).")
  var includeSwiftTests = false

  @Option(name: [.customShort("j"), .customLong("jobs")],
          help: "The number of mutations which are tested concurrently. Default: derived from the number of CPUs and tests.")
  var jobs: Int?

  @Option(help: "The path to lit.py. Default: derived from LLVM_MAIN_SRC_DIR in the CMake cache of the build directory.")
  var lit: String?

  @Option(help: "The ninja target to build.")
  var buildTarget: String = "swift-frontend"

  @Option(help: "Timeout for building in seconds.")
  var buildTimeout: Int = 3600

  @Option(help: "The maximum number of builds for removing mutations which don't compile.")
  var maxBuildIterations: Int = 20

  @Option(help: "Timeout for running the tests of a mutation in seconds. Default: derived from the baseline test run.")
  var testTimeout: Int?

  @Option(help: "Directory for build and test logs. Default: a new temporary directory.")
  var logDir: String?

  @Option(help: "Write a JSON report to this file.")
  var report: String?

  @Flag(help: "Only list the source files, tests and possible mutations; don't build or run anything.")
  var list = false

  @Flag(help: """
    Don't restore the original source files and don't rebuild the compiler at the end. \
    The sources and the compiler stay instrumented. Restore them later with --restore-sources.
    """)
  var keepInstrumentedSources = false

  @Flag(help: "Restore source files which were left instrumented by a previous run, rebuild the compiler and exit.")
  var restoreSources = false

  mutating func validate() throws {
    if restoreSources {
      return
    }
    if passName == nil && (files.isEmpty || tests.isEmpty) {
      throw ValidationError("either --pass or --file and --test must be specified")
    }
    if let jobs, jobs < 1 || jobs >= maxConcurrentProcesses {
      throw ValidationError("invalid number of jobs")
    }
    if let lines, parseLineRange(lines) == nil {
      throw ValidationError("invalid line range '\(lines)', expected <first>-<last>")
    }
  }

  func run() throws {
    let paths = try Paths(buildDir: buildDir, lit: lit, logDir: logDir,
                          runName: passName ?? "files")
    let guardian = SourceFileGuard(journalDirectory: paths.buildDir.appendingPathComponent(".mutation-tester-journal"))
    let recoveredFiles = try guardian.recoverFromJournal()
    for recovered in recoveredFiles {
      output("restored \(paths.relativeToSwiftDir(recovered)), which was left instrumented by a previous run")
    }
    if restoreSources {
      if recoveredFiles.isEmpty {
        output("no instrumented source files found")
      }
      output("rebuilding \(buildTarget) ...")
      let build = try Runner.build(paths: paths, target: buildTarget, timeout: TimeInterval(buildTimeout),
                                   logFile: paths.logDir.appendingPathComponent("restore-build.log"))
      if !build.result.succeeded {
        throw ProcessError(description: "build failed, see \(build.log.path)")
      }
      return
    }

    // Find the source files and tests.

    let sourceFiles = try findSourceFiles(paths)
    let tests = try findTests(paths)

    // Collect all possible mutations.

    let kindSet = kinds.isEmpty ? Set(MutationKind.allCases) : Set(kinds)
    let lineRange = lines.flatMap(parseLineRange)
    var originals: [String: String] = [:]
    var mutations: [Mutation] = []
    for file in sourceFiles {
      let source = try String(contentsOfFile: file, encoding: .utf8)
      originals[file] = source
      let fileMutations = MutationCollector.collect(in: source, file: file, kinds: kindSet)
        .filter { lineRange?.contains($0.line) ?? true }
        .sorted { ($0.line, $0.column) < ($1.line, $1.column) }
      for var m in fileMutations {
        m.id = mutations.count + 1
        mutations.append(m)
      }
    }
    if !selectedMutations.isEmpty {
      let selected = Set(selectedMutations)
      mutations.removeAll { !selected.contains($0.id) }
    }

    if let passName {
      output("pass:        \(passName)")
    }
    for file in sourceFiles {
      let count = mutations.filter { $0.file == file }.count
      output("source file: \(paths.relativeToSwiftDir(file)) (\(count) mutations)")
    }
    for test in tests {
      output("test:        \(paths.relativeToSwiftDir(test))")
    }

    if list {
      output("mutations:")
      for m in mutations {
        output("  \(m.id): \(paths.relativeToSwiftDir(m.file)):\(m.line):\(m.column): [\(m.kind.rawValue)] \(m.summary)")
      }
      return
    }
    if mutations.isEmpty {
      throw ValidationError("no mutations found")
    }
    output("logs:        \(paths.logDir.path)")
    output("")

    // With --keep-instrumented-sources the files are not restored on interrupt, either.
    // The journal is kept, so that they can be restored with --restore-sources (or by the next run).
    SourceFileGuard.installSignalHandlers(restoreSources: !keepInstrumentedSources)

    let cpuCount = ProcessInfo.processInfo.activeProcessorCount
    // The lit startup time is significant compared to running the (typically few) tests of a
    // mutation. Therefore it's faster to run many mutations in parallel.
    let workers = jobs ?? max(1, cpuCount / 2)
    let runner = try Runner(paths: paths, buildTarget: buildTarget, buildTimeout: TimeInterval(buildTimeout),
                            workers: workers, litThreads: max(2, cpuCount / workers))

    // At the end (also in case of an error): restore the original sources and rebuild the compiler.
    var finished = false
    func finish() {
      finished = true
      if keepInstrumentedSources || !guardian.hasInstrumentedFiles {
        return
      }
      guardian.restoreOrExit()
      output("")
      output("rebuilding \(buildTarget) from the original sources ...")
      if let finalBuild = try? runner.build(logName: "final-build.log"), !finalBuild.result.succeeded {
        output("warning: final build failed, see \(finalBuild.log.path)")
      }
    }
    defer {
      if !finished { finish() }
    }
    defer {
      if keepInstrumentedSources && guardian.hasInstrumentedFiles {
        output("")
        output("note: the source files and \(buildTarget) are still instrumented:")
        for file in sourceFiles {
          output("  \(paths.relativeToSwiftDir(file))")
        }
        output("Restore them with --restore-sources.")
      }
    }

    // Build the compiler with all mutations instrumented.
    // The source files stay instrumented until all tests have run.

    let notCompilable = try buildInstrumentedCompiler(mutations: mutations, originals: originals,
                                                      runner: runner, guardian: guardian, paths: paths)
    let testedMutations = mutations.filter { notCompilable[$0.id] == nil }
    output("\(testedMutations.count) mutations compiled, \(notCompilable.count) mutations removed because they don't compile")
    output("")

    // Baseline: run all tests without an active mutation.

    output("baseline: running tests ...")
    let baseline = try runner.runTests(tests, mutation: 0, excluding: [], worker: 0, logName: "baseline-tests.log",
                                       timeout: 4 * 3600, stopAtFirstFailure: false)
    for t in baseline.failing {
      output("  note: excluding test which fails without mutation: \(t)")
    }
    if baseline.passedCount == 0 {
      throw ProcessError(description: "no tests pass without mutation, see \(baseline.log.path)")
    }
    let testTimeout = TimeInterval(self.testTimeout ?? max(10, Int((baseline.result.duration * 5).rounded(.up))))
    output(String(format: "baseline: %d tests passed in %.0f s (test timeout for mutations: %.0f s)",
                  baseline.passedCount, baseline.result.duration, testTimeout))
    output("")

    // Test all mutations.

    output("testing \(testedMutations.count) mutations (\(workers) in parallel) ...")
    let results = try testMutations(testedMutations, tests: tests, excluding: baseline.failing, originals: originals,
                                    runner: runner, paths: paths, timeout: testTimeout)
    let allResults = results + mutations.compactMap { m in
      notCompilable[m.id].map { error in
        makeResult(m, outcome: .notCompilable, killedBy: [], compileError: error, testLog: nil,
                   originals: originals, paths: paths)
      }
    }

    finish()

    // Report.

    printSummary(results: allResults)
    if !results.isEmpty && results.allSatisfy({ $0.outcome == .survived }) {
      output("")
      output("warning: all mutations survived. Check if the `-mutation-test` option reaches the compiler, " +
             "e.g. in \(paths.logDir.path)/mutation-1-tests.log")
    }
    if let report {
      let encoder = JSONEncoder()
      encoder.outputFormatting = [.prettyPrinted, .sortedKeys]
      let data = try encoder.encode(Report(pass: passName, sourceFiles: sourceFiles, tests: tests,
                                           results: allResults.sorted { $0.mutation.id < $1.mutation.id }))
      try data.write(to: URL(fileURLWithPath: report))
      output("report written to \(report)")
    }
    if allResults.contains(where: { $0.outcome == .survived }) {
      throw ExitCode(1)
    }
  }

  // MARK: - Finding source files and tests

  private func findSourceFiles(_ paths: Paths) throws -> [String] {
    var result: [String] = []
    if let passName {
      result = try findPassSourceFiles(passName, in: paths.optimizerDir)
      if result.isEmpty {
        throw ValidationError("no source file in \(paths.optimizerDir.path) registers a pass named '\(passName)'")
      }
    }
    for file in files {
      // E.g. "SwiftCompilerSources/Sources/Optimizer/Utilities/X.swift" (as printed in the header),
      // "SIL/Utilities/Y.swift" or "Utilities/X.swift".
      let url = try resolve(file, relativeTo: [cwd, paths.swiftDir, paths.compilerSourcesDir, paths.optimizerDir],
                            what: "file")
      guard paths.mutatableModuleDirs.contains(where: { url.path.hasPrefix($0.path + "/") }) else {
        throw ValidationError("""
          \(url.path) is not in the SIL or Optimizer module of SwiftCompilerSources.
          Only files of these modules can be mutated, because the `mutationTest()` function \
          is defined in the SIL module.
          """)
      }
      result.append(url.path)
    }
    return uniqued(result)
  }

  private func findTests(_ paths: Paths) throws -> [String] {
    var result: [String] = []
    if let passName {
      let extensions: Set<String> = includeSwiftTests ? ["sil", "swift"] : ["sil"]
      let testDir = paths.testDir.appendingPathComponent("SILOptimizer")
      let enumerator = FileManager.default.enumerator(at: testDir, includingPropertiesForKeys: nil)!
      for case let url as URL in enumerator where extensions.contains(url.pathExtension) {
        guard let contents = try? String(contentsOf: url, encoding: .utf8) else {
          continue
        }
        if runLinesInvoke(pass: passName, in: contents) {
          result.append(url.standardizedFileURL.path)
        }
      }
      if result.isEmpty && tests.isEmpty {
        throw ValidationError("no test in test/SILOptimizer contains 'RUN: ... -\(passName)', use --test")
      }
      result.sort()
    }
    for test in tests {
      // E.g. "test/SILOptimizer/x.sil", "validation-test/SILOptimizer/y.sil" or "SILOptimizer/x.sil".
      let hasSuitePrefix = paths.testSuites.contains { test.hasPrefix($0.name + "/") }
      let bases = hasSuitePrefix ? [paths.swiftDir, cwd] : [cwd, paths.testDir]
      let url = try resolve(test, relativeTo: bases, what: "test")
      guard paths.testSuite(containing: url.path) != nil else {
        let suiteNames = paths.testSuites.map(\.name).joined(separator: " or ")
        throw ValidationError("\(url.path) is not in a lit test suite (\(suiteNames)) of \(paths.swiftDir.path)")
      }
      result.append(url.path)
    }
    // Remove tests which are contained in a test directory.
    let directories = result.filter { path in
      var isDir: ObjCBool = false
      return FileManager.default.fileExists(atPath: path, isDirectory: &isDir) && isDir.boolValue
    }
    result.removeAll { test in directories.contains { test.hasPrefix($0 + "/") } }
    return uniqued(result)
  }

  private var cwd: URL { URL(fileURLWithPath: FileManager.default.currentDirectoryPath) }

  private func resolve(_ path: String, relativeTo bases: [URL], what: String) throws -> URL {
    let candidates = path.hasPrefix("/") ? [URL(fileURLWithPath: path)]
                                         : bases.map { $0.appendingPathComponent(path) }
    guard let url = candidates.first(where: { FileManager.default.fileExists(atPath: $0.path) }) else {
      throw ValidationError("\(what) not found: \(path)")
    }
    return url.standardizedFileURL
  }

  /// Returns all source files in the Optimizer directory which register the pass.
  private func findPassSourceFiles(_ passName: String, in optimizerDir: URL) throws -> [String] {
    var result: [String] = []
    let enumerator = FileManager.default.enumerator(at: optimizerDir, includingPropertiesForKeys: nil)!
    for case let url as URL in enumerator where url.pathExtension == "swift" {
      let source = try String(contentsOf: url, encoding: .utf8)
      // Quick pre-check to avoid parsing all files.
      guard source.contains("\"\(passName)\"") else {
        continue
      }
      if PassRegistrationFinder.passNames(in: source).contains(passName) {
        result.append(url.standardizedFileURL.path)
      }
    }
    return result.sorted()
  }

  // MARK: - Building

  /// Instruments the source files with all mutations and builds the compiler.
  /// Mutations which don't compile are removed and the compiler is built again.
  /// Returns the mutations which don't compile (id -> error message).
  private func buildInstrumentedCompiler(mutations: [Mutation], originals: [String: String], runner: Runner,
                                         guardian: SourceFileGuard, paths: Paths) throws -> [Int: String] {
    var disabled: [Int: String] = [:]
    var buildCount = 0
    while true {
      let enabled = mutations.filter { disabled[$0.id] == nil }
      var instrumented: [String: InstrumentedFile] = [:]
      for (file, source) in originals {
        instrumented[file] = Instrumenter.instrument(source: source, mutations: enabled.filter { $0.file == file })
      }

      // First check for syntax errors, which is much faster than building.
      var newlyDisabled: [Int: String] = [:]
      for (file, instr) in instrumented {
        for error in syntaxErrors(in: instr.text) {
          let ids = try attribute(errorAt: error.utf8Offset, message: error.message, in: file, instr, enabled,
                                  originals: originals, paths: paths)
          for id in ids { newlyDisabled[id] = newlyDisabled[id] ?? "syntax error: \(error.message)" }
        }
      }
      if !newlyDisabled.isEmpty {
        output("removing \(newlyDisabled.count) mutations with syntax errors")
        disabled.merge(newlyDisabled) { a, _ in a }
        continue
      }

      buildCount += 1
      if buildCount > maxBuildIterations {
        throw ProcessError(description: "still compile errors after \(maxBuildIterations) builds, use --max-build-iterations")
      }
      try guardian.writeInstrumented(instrumented.mapValues(\.bytes), originals: originals)
      output("building \(buildTarget) with \(enabled.count) instrumented mutations (build \(buildCount)) ...")
      let build = try runner.build(logName: "build-\(buildCount).log")
      if build.result.succeeded {
        return disabled
      }
      let errors = compileErrors(inLog: build.log)
      for error in errors {
        guard let instr = instrumented[error.file] else {
          throw ProcessError(description: "build failed with an error in a not-mutated file, see \(build.log.path)")
        }
        guard let offset = instr.offset(line: error.line, column: error.column) else {
          continue
        }
        let ids = try attribute(errorAt: offset, message: error.message, in: error.file, instr, enabled,
                                originals: originals, paths: paths)
        for id in ids { newlyDisabled[id] = newlyDisabled[id] ?? error.message }
      }
      if newlyDisabled.isEmpty {
        throw ProcessError(description: "build failed, see \(build.log.path)")
      }
      output("  removing \(newlyDisabled.count) mutations which don't compile")
      disabled.merge(newlyDisabled) { a, _ in a }
    }
  }

  /// Returns the mutations which are responsible for an error at `offset` in the instrumented file.
  private func attribute(errorAt offset: Int, message: String, in file: String, _ instr: InstrumentedFile,
                         _ enabled: [Mutation], originals: [String: String], paths: Paths) throws -> [Int] {
    if let id = instr.innermostMutation(containing: offset) {
      return [id]
    }
    // The error is not located in instrumented code, e.g. a "the compiler is unable to type-check this
    // expression in reasonable time" error at the start of a statement, or a "missing return" error at the
    // end of a function caused by a removed call. Remove all mutations of the innermost enclosing statement
    // (or declaration, closure, function) which contains mutations.
    let original = originals[file]!
    let originalOffset = instr.originalOffset(forInstrumentedOffset: offset)
    for scope in ScopeFinder.enclosingScopes(of: originalOffset, in: original) {
      let ids = enabled.filter { $0.file == file && scope.contains($0.utf8Range.lowerBound) }.map(\.id)
      if !ids.isEmpty {
        return ids
      }
    }
    throw ProcessError(description: "cannot attribute error to a mutation: \(paths.relativeToSwiftDir(file)): \(message)")
  }

  private struct CompileError {
    let file: String
    let line: Int
    let column: Int
    let message: String
  }

  /// Parses errors like `/path/to/file.swift:12:34: error: message`.
  private func compileErrors(inLog log: URL) -> [CompileError] {
    let contents = (try? String(contentsOf: log, encoding: .utf8)) ?? ""
    var result: [CompileError] = []
    for line in contents.split(separator: "\n") {
      guard let errorRange = line.range(of: ": error: ") else {
        continue
      }
      let location = line[..<errorRange.lowerBound].split(separator: ":", omittingEmptySubsequences: false)
      guard location.count >= 3,
            let lineNumber = Int(location[location.count - 2]),
            let column = Int(location[location.count - 1]) else {
        continue
      }
      let file = location.dropLast(2).joined(separator: ":")
      result.append(CompileError(file: URL(fileURLWithPath: file).standardizedFileURL.path,
                                 line: lineNumber, column: column,
                                 message: String(line[errorRange.upperBound...])))
    }
    return result
  }

  // MARK: - Testing

  private func testMutations(_ mutations: [Mutation], tests: [String], excluding excludedTests: [String],
                             originals: [String: String], runner: Runner, paths: Paths,
                             timeout: TimeInterval) throws -> [MutationResult] {
    let total = mutations.count
    let state = SharedState(progress: ProgressReporter(total: total))
    let workers = min(runner.workers, mutations.count)

    DispatchQueue.concurrentPerform(iterations: workers) { worker in
      while let index = state.nextIndex(limit: total) {
        let mutation = mutations[index]
        let result: MutationResult
        do {
          let testRun = try runner.runTests(tests, mutation: mutation.id, excluding: excludedTests, worker: worker,
                                            logName: "mutation-\(mutation.id)-tests.log", timeout: timeout,
                                            stopAtFirstFailure: true)
          let outcome: MutationResult.Outcome
          switch testRun.result.termination {
            case .exited(0):
              outcome = .survived
            case .timedOut:
              outcome = .timedOut
            default:
              outcome = .killed
          }
          result = makeResult(mutation, outcome: outcome, killedBy: testRun.failing.sorted(), compileError: nil,
                              testLog: testRun.log.path, originals: originals, paths: paths)
        } catch {
          state.setError(error)
          return
        }
        state.add(result)
      }
    }
    state.progress.finish()
    if let error = state.error {
      throw error
    }
    return state.results
  }

  private func makeResult(_ mutation: Mutation, outcome: MutationResult.Outcome, killedBy: [String],
                          compileError: String?, testLog: String?,
                          originals: [String: String], paths: Paths) -> MutationResult {
    let original = originals[mutation.file]!
    return MutationResult(mutation: mutation,
                          location: "\(paths.relativeToSwiftDir(mutation.file)):\(mutation.line):\(mutation.column)",
                          outcome: outcome, killedBy: killedBy, compileError: compileError,
                          originalLine: sourceLine(mutation.line, in: original),
                          mutatedLine: sourceLine(mutation.line, in: mutation.apply(to: original)),
                          testLog: testLog)
  }

  // MARK: - Reporting

  private func printSummary(results: [MutationResult]) {
    let killed = results.filter { $0.outcome == .killed || $0.outcome == .timedOut }
    let survived = results.filter { $0.outcome == .survived }.sorted { $0.mutation.id < $1.mutation.id }
    let notCompilable = results.filter { $0.outcome == .notCompilable }
    let tested = killed.count + survived.count

    output("")
    output("==================== Summary ====================")
    if let passName {
      output("pass:              \(passName)")
    }
    output("tested mutations:  \(tested)")
    output("killed:            \(killed.count)")
    output("survived:          \(survived.count)")
    output("not compilable:    \(notCompilable.count)")
    if tested > 0 {
      output(String(format: "mutation score:    %.1f%%", 100 * Double(killed.count) / Double(tested)))
    }
    if !survived.isEmpty {
      output("")
      output("Surviving mutations (bugs which are not detected by any test):")
      for r in survived {
        output("")
        output("  \(r.location): [\(r.mutation.kind.rawValue)] \(r.mutation.summary)  (--mutation \(r.mutation.id))")
        if r.originalLine != r.mutatedLine {
          output("    - \(r.originalLine.trimmingCharacters(in: .whitespaces))")
          output("    + \(r.mutatedLine.trimmingCharacters(in: .whitespaces))")
        }
      }
    }
  }
}

/// State which is shared between the concurrent workers.
private final class SharedState: @unchecked Sendable {
  private let lock = NSLock()
  private var next = 0
  private(set) var results: [MutationResult] = []
  private(set) var error: (any Error)? = nil
  let progress: ProgressReporter

  init(progress: ProgressReporter) {
    self.progress = progress
  }

  func nextIndex(limit: Int) -> Int? {
    lock.withLock {
      guard next < limit && error == nil else {
        return nil
      }
      next += 1
      return next - 1
    }
  }

  func add(_ result: MutationResult) {
    lock.withLock {
      results.append(result)
      progress.report(result)
    }
  }

  func setError(_ e: any Error) {
    lock.withLock {
      if error == nil { error = e }
    }
  }
}

/// Writes a line to stdout without buffering.
func output(_ line: String) {
  FileHandle.standardOutput.write(Data((line + "\n").utf8))
}

private func parseLineRange(_ text: String) -> ClosedRange<Int>? {
  let parts = text.split(separator: "-")
  guard parts.count == 2, let first = Int(parts[0]), let last = Int(parts[1]), first <= last else {
    return nil
  }
  return first...last
}

private func uniqued(_ paths: [String]) -> [String] {
  var seen = Set<String>()
  return paths.filter { seen.insert($0).inserted }
}

private func sourceLine(_ line: Int, in source: String) -> String {
  let lines = source.split(separator: "\n", omittingEmptySubsequences: false)
  return line >= 1 && line <= lines.count ? String(lines[line - 1]) : ""
}

struct MutationResult: Codable, Sendable {
  enum Outcome: String, Codable, Sendable {
    case killed, survived, timedOut, notCompilable
  }
  let mutation: Mutation
  let location: String
  let outcome: Outcome
  let killedBy: [String]
  let compileError: String?
  let originalLine: String
  let mutatedLine: String
  let testLog: String?
}

struct Report: Codable {
  let pass: String?
  let sourceFiles: [String]
  let tests: [String]
  let results: [MutationResult]
}
