//===--- OutputDir.swift -------------------------------------------------===//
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

public struct OutputDir {
  public var path: AbsolutePath
  /// Whether crashers should be categorized into sub-directories, or added
  /// as a flat list.
  public var categorized: Bool

  public init(_ path: AbsolutePath, categorized: Bool) {
    self.path = path
    self.categorized = categorized
  }

  func outputDir(for reproducer: Reproducer) -> AbsolutePath {
    guard categorized else { return path }
    if reproducer.isForCxxInterop {
      return path.appending("CxxInterop")
    }
    if reproducer.isForAutoDiff {
      return path.appending("AutoDiff")
    }
    return switch reproducer.kind {
    case .typecheck: path.appending("Sema")
    case .emitSILGen: path.appending("SILGen")
    case .emitSIL: path.appending("SIL")
    case .emitIRGen: path.appending("IRGen")
    case .emitIR, .emitObject: path.appending("LLVM")
    case .emitModule: path.appending("Serialization")
    case .complete: path.appending("IDE")
    case .custom: path.appending("Misc")
    }
  }
}
