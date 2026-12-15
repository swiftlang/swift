//===--- Utils.swift ------------------------------------------------------===//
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

extension Toolchain {
  /// A toolchain whose compiler is a shell script running `script`.
  static func standIn(running script: String, in dir: AbsolutePath) throws -> Self {
    let swiftPath = dir.appending("swift-frontend")
    try swiftPath.write("""
      #!/bin/sh
      \(script)

      """)
    try swiftPath.chmod(.executable)
    return Toolchain(swiftPath: swiftPath, sdkPath: dir)
  }
}

extension AbsolutePath {
  /// Writes a Swift input file named `name` into this directory.
  func writingInput(named name: String = "input.swift") throws -> AbsolutePath {
    let input = appending(name)
    try input.write("struct S {}\n")
    return input
  }
}
