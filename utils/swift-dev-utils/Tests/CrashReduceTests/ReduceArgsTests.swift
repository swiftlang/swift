//===--- ReduceArgsTests.swift --------------------------------------------===//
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

@testable import CrashReduce
import Testing

@Suite
struct ReduceArgsTests {
  /// Defines a shell function `crash <symbol>` that makes the stand-in
  /// compiler crash with a stack dump whose signature is `<symbol>`.
  private static let crashFunction = """
    crash() {
      echo 'Stack dump without symbol names:' >&2
      echo "0  swift-frontend 0x0000000100000000 $1 + 12" >&2
      kill -SEGV $$
    }
    """

  private static func reproducers(
    using toolchain: Toolchain, in dir: AbsolutePath
  ) throws -> ProcessReproducers {
    let outputDir = dir.appending("out")
    return try ProcessReproducers(
      from: nil,
      to: OutputDirs(main: outputDir, ideCrashers: outputDir, cxxCrashers: outputDir),
      otherInputs: [], toolchain: toolchain, quickMode: false,
      deleteInputs: false, reprocess: false, ignoreExisting: true,
      fileIssues: false, frontendArgs: [], checkOnly: false
    )
  }

  private static func input(
    in dir: AbsolutePath, extraArgs: [String]
  ) throws -> PotentialCrasher {
    PotentialCrasher.typecheck(try FuzzerInput(from: dir.writingInput()))
      .withExtraArgs(extraArgs.map { .value($0) })
  }

  @Test
  func removesTheArgsTheCrashDoesNotNeed() async throws {
    try await withTemporaryDirectory { dir in
      let toolchain = try Toolchain.standIn(running: """
        \(Self.crashFunction)
        case " $* " in *" -needed "*) crash 'swift::foo()' ;; esac
        """, in: dir)
      let reproducers = try Self.reproducers(using: toolchain, in: dir)
      let input = try Self.input(in: dir, extraArgs: [
        "-enable-experimental-feature", "Unneeded", "-needed", "-unneeded",
      ]).withSolverLimits()

      let reduced = try #require(
        try await reproducers.reduceArgs(of: input, matchingSignatures: nil)
      )
      #expect(!reduced.input.options.withSolverLimits)
      #expect(reduced.input.options.extraArgs == [.value("-needed")])
    }
  }

  @Test
  func returnsNilWhenNoArgCanBeRemoved() async throws {
    try await withTemporaryDirectory { dir in
      let toolchain = try Toolchain.standIn(running: """
        \(Self.crashFunction)
        case " $* " in *" -needed "*) crash 'swift::foo()' ;; esac
        """, in: dir)
      let reproducers = try Self.reproducers(using: toolchain, in: dir)
      let input = try Self.input(in: dir, extraArgs: ["-needed"])

      #expect(
        try await reproducers.reduceArgs(of: input, matchingSignatures: nil) == nil
      )
    }
  }

  @Test
  func keepsTheArgsTheMatchingSignatureNeeds() async throws {
    try await withTemporaryDirectory { dir in
      // Without -flag the compiler still crashes, but with another signature.
      let toolchain = try Toolchain.standIn(running: """
        \(Self.crashFunction)
        case " $* " in
          *" -flag "*) crash 'swift::withFlag()' ;;
          *) crash 'swift::withoutFlag()' ;;
        esac
        """, in: dir)
      let reproducers = try Self.reproducers(using: toolchain, in: dir)
      let input = try Self.input(in: dir, extraArgs: ["-flag"])
      let original = try #require(try await reproducers.checkCrash(of: input))

      #expect(
        try await reproducers.reduceArgs(
          of: input, matchingSignatures: original.signatures
        ) == nil
      )

      let reduced = try #require(
        try await reproducers.reduceArgs(of: input, matchingSignatures: nil)
      )
      #expect(reduced.input.options.extraArgs.isEmpty)
      #expect(reduced.primarySig != original.primarySig)
    }
  }
}
