//===--- Runner.swift - Build swift-frontend and run lit tests ------------===//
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

import ArgumentParser
import Foundation

/// All the paths needed by the tool.
struct Paths {
  let swiftDir: URL
  let buildDir: URL
  let lit: URL
  /// The lit test suites. The first one is the `test` suite, which always exists.
  let testSuites: [TestSuite]
  let logDir: URL

  var compilerSourcesDir: URL { swiftDir.appendingPathComponent("SwiftCompilerSources/Sources") }
  var optimizerDir: URL { compilerSourcesDir.appendingPathComponent("Optimizer") }

  /// The SwiftCompilerSources modules which can be mutated: the `mutationTest()` function is
  /// defined in the SIL module and therefore available in the SIL and Optimizer modules.
  var mutatableModuleDirs: [URL] { ["SIL", "Optimizer"].map { compilerSourcesDir.appendingPathComponent($0) } }
  var testDir: URL { swiftDir.appendingPathComponent("test") }

  init(buildDir: String, lit: String?, logDir: String?, runName: String) throws {
    let fm = FileManager.default
    let cwd = URL(fileURLWithPath: fm.currentDirectoryPath)

    let resolvedBuildDir = URL(fileURLWithPath: buildDir, relativeTo: cwd).standardizedFileURL
    guard fm.fileExists(atPath: resolvedBuildDir.appendingPathComponent("build.ninja").path) else {
      throw ValidationError("""
        \(resolvedBuildDir.path) is not a ninja build directory (no build.ninja found).
        Run the tool in the swift build directory or use --build-dir.
        """)
    }
    self.buildDir = resolvedBuildDir

    // The source directories are taken from the CMake cache of the build directory.
    let cmakeCache = resolvedBuildDir.appendingPathComponent("CMakeCache.txt")
    guard let cacheContents = try? String(contentsOf: cmakeCache, encoding: .utf8) else {
      throw ValidationError("cannot read \(cmakeCache.path)")
    }
    func cacheValue(_ name: String) -> String? {
      for line in cacheContents.split(separator: "\n") where line.hasPrefix(name + ":") {
        if let eq = line.firstIndex(of: "=") {
          return String(line[line.index(after: eq)...])
        }
      }
      return nil
    }
    guard let swiftSourceDir = cacheValue("CMAKE_HOME_DIRECTORY") else {
      throw ValidationError("no CMAKE_HOME_DIRECTORY in \(cmakeCache.path)")
    }
    self.swiftDir = URL(fileURLWithPath: swiftSourceDir).standardizedFileURL
    guard fm.fileExists(atPath: self.swiftDir.appendingPathComponent("SwiftCompilerSources/Sources/Optimizer").path) else {
      throw ValidationError("\(self.swiftDir.path) (the source directory of \(buildDir)) is not a swift repository")
    }

    // Check that the swift sources support mutation testing. Otherwise all mutations would silently survive,
    // e.g. because lit ignores the unknown `mutation_test` parameter.
    let requirements = [
      ("test/lit.cfg", "'mutation_test'"),
      ("lib/SIL/Utils/Test.cpp", "\"mutation-test\""),
      ("SwiftCompilerSources/Sources/SIL/Utilities/Test.swift", "func mutationTest()"),
    ]
    for (file, marker) in requirements {
      let contents = (try? String(contentsOf: swiftDir.appendingPathComponent(file), encoding: .utf8)) ?? ""
      guard contents.contains(marker) else {
        throw ValidationError("""
          \(swiftDir.path)/\(file) doesn't support mutation testing (it doesn't contain \(marker)).
          The swift sources of the build directory need the `-mutation-test` option and the lit `mutation_test` parameter.
          """)
      }
    }

    // E.g. swift-macosx-arm64 -> test-macosx-arm64/lit.site.cfg and validation-test-macosx-arm64/lit.site.cfg
    func findSiteConfigDir(prefix: String) -> URL? {
      let buildDir = resolvedBuildDir
      let name = buildDir.lastPathComponent
      if name.hasPrefix("swift-") {
        let candidate = buildDir.appendingPathComponent(prefix + name.dropFirst("swift-".count))
        if fm.fileExists(atPath: candidate.appendingPathComponent("lit.site.cfg").path) {
          return candidate
        }
      }
      let contents = (try? fm.contentsOfDirectory(atPath: buildDir.path)) ?? []
      return contents.filter { $0.hasPrefix(prefix) }.sorted().lazy
                     .map { buildDir.appendingPathComponent($0) }
                     .first { fm.fileExists(atPath: $0.appendingPathComponent("lit.site.cfg").path) }
    }
    guard let testSiteConfigDir = findSiteConfigDir(prefix: "test-") else {
      throw ValidationError("no test-*/lit.site.cfg found in \(resolvedBuildDir.path)")
    }
    var suites = [TestSuite(name: "test", sourceDir: swiftDir.appendingPathComponent("test"),
                            siteConfigDir: testSiteConfigDir, litSuiteNamePrefix: "Swift(")]
    if let validationSiteConfigDir = findSiteConfigDir(prefix: "validation-test-") {
      suites.append(TestSuite(name: "validation-test", sourceDir: swiftDir.appendingPathComponent("validation-test"),
                              siteConfigDir: validationSiteConfigDir, litSuiteNamePrefix: "Swift-validation("))
    }
    self.testSuites = suites

    if let lit {
      self.lit = URL(fileURLWithPath: lit, relativeTo: cwd).standardizedFileURL
    } else if let llvmSourceDir = cacheValue("LLVM_MAIN_SRC_DIR") {
      self.lit = URL(fileURLWithPath: llvmSourceDir).appendingPathComponent("utils/lit/lit.py")
    } else {
      self.lit = swiftDir.deletingLastPathComponent().appendingPathComponent("llvm-project/llvm/utils/lit/lit.py")
    }
    guard fm.fileExists(atPath: self.lit.path) else {
      throw ValidationError("lit not found at \(self.lit.path), use --lit")
    }

    if let logDir {
      self.logDir = URL(fileURLWithPath: logDir, relativeTo: cwd).standardizedFileURL
    } else {
      let formatter = DateFormatter()
      formatter.dateFormat = "yyyyMMdd-HHmmss"
      self.logDir = fm.temporaryDirectory
        .appendingPathComponent("mutation-tester/\(runName)-\(formatter.string(from: Date()))")
    }
    try fm.createDirectory(at: self.logDir, withIntermediateDirectories: true)
  }

  /// Returns the test suite which contains `path` (a test file or directory), if any.
  func testSuite(containing path: String) -> TestSuite? {
    return testSuites.first { path == $0.sourceDir.path || path.hasPrefix($0.sourceDir.path + "/") }
  }

  func relativeToSwiftDir(_ path: String) -> String {
    let prefix = swiftDir.path + "/"
    return path.hasPrefix(prefix) ? String(path.dropFirst(prefix.count)) : path
  }
}

/// A lit test suite, i.e. `test` or `validation-test`.
struct TestSuite {
  /// "test" or "validation-test"
  let name: String

  /// E.g. `<swift>/test`
  let sourceDir: URL

  /// The directory of the lit site config in the build directory, e.g. `<build>/test-macosx-arm64`.
  let siteConfigDir: URL

  /// The prefix of the suite name in lit's output, e.g. "Swift(" for "Swift(macosx-arm64) :: ...".
  let litSuiteNamePrefix: String
}

/// Builds the compiler and runs lit tests.
struct Runner {
  let paths: Paths
  let buildTarget: String
  let buildTimeout: TimeInterval

  /// The number of lit runs which can be executed concurrently.
  let workers: Int

  /// The number of threads for each lit run (`lit -j`).
  let litThreads: Int

  init(paths: Paths, buildTarget: String, buildTimeout: TimeInterval, workers: Int, litThreads: Int) throws {
    self.paths = paths
    self.buildTarget = buildTarget
    self.buildTimeout = buildTimeout
    self.workers = workers
    self.litThreads = litThreads
    try setUpWorkerSiteConfigs()
  }

  func build(logName: String) throws -> (result: ProcessResult, log: URL) {
    return try Self.build(paths: paths, target: buildTarget, timeout: buildTimeout,
                          logFile: paths.logDir.appendingPathComponent(logName))
  }

  static func build(paths: Paths, target: String, timeout: TimeInterval,
                    logFile: URL) throws -> (result: ProcessResult, log: URL) {
    let result = try runProcess(["ninja", "-C", paths.buildDir.path, target], logFile: logFile, timeout: timeout)
    return (result, logFile)
  }

  /// Concurrent lit runs must not share the same test output directory (`%t`). Therefore each
  /// worker gets its own copy of the lit site configs: a site config uses its own directory as
  /// the test execution root.
  /// The tests are passed to lit with their paths in these execution roots. This lets lit pick the
  /// right site config for each test suite.
  private func execRoot(of suite: TestSuite, worker: Int) -> URL {
    return paths.logDir.appendingPathComponent("lit-worker-\(worker)/\(suite.name)")
  }

  private func setUpWorkerSiteConfigs() throws {
    let fm = FileManager.default
    for suite in paths.testSuites {
      let configFiles = try fm.contentsOfDirectory(atPath: suite.siteConfigDir.path).filter { $0.hasSuffix(".cfg") }
      for worker in 0..<workers {
        let dir = execRoot(of: suite, worker: worker)
        try fm.createDirectory(at: dir, withIntermediateDirectories: true)
        for file in configFiles {
          let dest = dir.appendingPathComponent(file)
          try? fm.removeItem(at: dest)
          try fm.copyItem(at: suite.siteConfigDir.appendingPathComponent(file), to: dest)
        }
      }
    }
  }

  /// Maps a test file or directory in the swift repository to its path in the execution root of `worker`.
  private func execPath(of test: String, worker: Int) throws -> String {
    guard let suite = paths.testSuite(containing: test) else {
      throw ProcessError(description: "\(test) is not in a lit test suite")
    }
    let relative = test.dropFirst(suite.sourceDir.path.count)
    return execRoot(of: suite, worker: worker).path + relative
  }

  struct TestRun {
    let result: ProcessResult
    let log: URL

    /// Tests (relative to the swift directory, e.g. "test/SILOptimizer/x.sil") which failed or unexpectedly passed.
    let failing: [String]

    /// The number of tests which passed (or were expected to fail).
    let passedCount: Int
  }

  /// Runs `tests` (paths of test files or directories) with the `mutation_test` lit parameter.
  func runTests(_ tests: [String], mutation: Int, excluding excludedTests: [String], worker: Int,
                logName: String, timeout: TimeInterval, stopAtFirstFailure: Bool) throws -> TestRun {
    let log = paths.logDir.appendingPathComponent(logName)
    var arguments = ["python3", paths.lit.path, "-sv", "-j", "\(litThreads)",
                     "--param", "mutation_test=\(mutation)"]
    if stopAtFirstFailure {
      arguments.append("--max-failures=1")
    }
    if !excludedTests.isEmpty {
      // lit matches the filter against the full test name, e.g. "Swift(macosx-arm64) :: SILOptimizer/x.sil".
      let regex = excludedTests.compactMap { test -> String? in
        guard let suite = paths.testSuite(containing: paths.swiftDir.appendingPathComponent(test).path) else {
          return nil
        }
        let relative = test.dropFirst(suite.name.count + 1)
        return "^" + regexEscaped(suite.litSuiteNamePrefix) + "[^)]*\\) :: " + regexEscaped(String(relative)) + "$"
      }.joined(separator: "|")
      arguments += ["--filter-out", regex]
    }
    arguments += try tests.map { try execPath(of: $0, worker: worker) }
    let result = try runProcess(arguments, logFile: log, timeout: timeout, slot: worker + 1)

    var failing: [String] = []
    var passedCount = 0
    let output = (try? String(contentsOf: log, encoding: .utf8)) ?? ""
    for line in output.split(separator: "\n") {
      // The summary, e.g. "  Passed: 2 (100.00%)". With multiple categories, the names are padded:
      //   "  Passed           : 30 (96.77%)"
      //   "  Expectedly Failed:  1 (3.23%)"
      if let colon = line.firstIndex(of: ":") {
        let category = line[..<colon].trimmingCharacters(in: .whitespaces)
        if category == "Passed" || category == "Expectedly Failed" {
          let count = line[line.index(after: colon)...].drop(while: { $0 == " " }).prefix(while: \.isNumber)
          passedCount += Int(count) ?? 0
        }
      }
      // E.g. "FAIL: Swift(macosx-arm64) :: SILOptimizer/copy-sinking.sil (1 of 3)"
      guard let colon = line.firstIndex(of: ":"),
            let separator = line.range(of: " :: ") else {
        continue
      }
      var testName = line[separator.upperBound...]
      if let countSuffix = testName.range(of: " (", options: .backwards) {
        testName = testName[..<countSuffix.lowerBound]
      }
      switch line[..<colon] {
        case "FAIL", "XPASS", "UNRESOLVED", "TIMEOUT":
          guard colon < separator.lowerBound else {
            continue
          }
          let litSuiteName = line[line.index(after: colon)..<separator.lowerBound].drop(while: { $0 == " " })
          let suite = paths.testSuites.first { litSuiteName.hasPrefix($0.litSuiteNamePrefix) } ?? paths.testSuites[0]
          failing.append(suite.name + "/" + testName)
        default:
          break
      }
    }
    return TestRun(result: result, log: log, failing: failing, passedCount: passedCount)
  }
}

private func regexEscaped(_ s: String) -> String {
  var result = ""
  for c in s {
    if "\\^$.|?*+()[]{}".contains(c) {
      result.append("\\")
    }
    result.append(c)
  }
  return result
}
