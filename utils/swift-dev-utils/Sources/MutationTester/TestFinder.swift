//===--- TestFinder.swift - Find the lit tests of a pass ------------------===//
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

/// Returns true if one of the `RUN:` lines in the lit test `contents` runs the pass `passName`,
/// i.e. contains the command line option `-<passName>`.
public func runLinesInvoke(pass passName: String, in contents: String) -> Bool {
  let option = "-" + passName
  for line in contents.split(whereSeparator: \.isNewline) {
    guard let runRange = line.firstRange(of: "RUN:") else {
      continue
    }
    let tokens = line[runRange.upperBound...].split(whereSeparator: { $0 == " " || $0 == "\t" })
    if tokens.contains(where: { $0 == option || $0.hasPrefix(option + "=") }) {
      return true
    }
  }
  return false
}
