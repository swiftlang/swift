//===--- ModeTests.swift --------------------------------------------------===//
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
import Foundation
import Testing

@Suite
struct ModeTests {
  private static func decoding(_ text: String) throws -> Reproducer {
    try #require(try Reproducer.decoding(Data(text.utf8)))
  }

  @Test
  func roundTripsThroughSerialization() throws {
    let text = """
      // {"extraArgs":["-cxx-interoperability-mode=default"],"kind":"emit-object","signature":"swift::foo()"}
      // RUN: not --crash %target-swift-frontend -emit-object -o /dev/null -cxx-interoperability-mode=default %s
      struct S {}

      """
    let reproducer = try Self.decoding(text)
    #expect(reproducer.kind == .emitObject)
    #expect(String(decoding: try reproducer.serialize(), as: UTF8.self) == text)
  }

  @Test(arguments: ["emit-ir", "emit-object"])
  func isCategorizedAsLLVM(_ kind: String) throws {
    let reproducer = try Self.decoding("""
      // {"kind":"\(kind)","signature":"swift::foo()"}
      struct S {}

      """)
    let root: AbsolutePath = "/crashers"
    let outputDir = OutputDir(root, categorized: true)
    #expect(outputDir.outputDir(for: reproducer) == root.appending("LLVM"))
  }

  static var compilerModes: [Reproducer.Options.Kind] {
    Reproducer.Options.Kind.allCases.filter {
      $0 != .complete && $0 != .custom
    }
  }

  @Test(arguments: compilerModes)
  func isTriedWhenOnlyCodeGenerationCrashes(
    _ mode: Reproducer.Options.Kind
  ) async throws {
    print("-frontend -\(mode.rawValue)")
    try await withTemporaryDirectory { dir in
      let laterModes = Self.compilerModes.drop(while: { $0 != mode })
      let matches = laterModes.map { mode in
        let suffix = mode == .typecheck ? "" : " -o /dev/null"
        return #"*" -frontend -\#(mode.rawValue)\#(suffix)"*) crash 'swift::foo()' ;;"#
      }.joined(separator: "\n")
      let toolchain = try Toolchain.standIn(running: """
        \(ReduceArgsTests.crashFunction)
        case " $* " in
          \(matches)
        esac
        """, in: dir)
      let reproducers = try ReduceArgsTests.reproducers(using: toolchain, in: dir)

      let (crashers, _) = try await reproducers.getAllNewCrashers(
        for: [try dir.writingInput()]
      )
      #expect(crashers.map(\.input.options.kind) == [mode])
    }
  }
}
