//===--- SpanTests.swift --------------------------------------------------===//
//
// This source file is part of the Swift.org open source project
//
// Copyright (c) 2024 - 2026 Apple Inc. and the Swift project authors
// Licensed under Apache License v2.0 with Runtime Library Exception
//
// See https://swift.org/LICENSE.txt for license information
// See https://swift.org/CONTRIBUTORS.txt for the list of Swift project authors
//
//===----------------------------------------------------------------------===//

// RUN: %target-run-stdlib-swift(-enable-experimental-feature CollectionLiteralsWithOwnership)

// REQUIRES: executable_test
// REQUIRES: swift_feature_CollectionLiteralsWithOwnership

import StdlibUnittest

var suite = TestSuite("Span Tests")
defer { runAllTests() }

suite.test("array literal as Span")
.require(.stdlib_6_6).code {
  guard #available(SwiftStdlib 6.6, *) else { return }

  let span: Span = [1, 2, 3, 4]
  for index in span.indices {
    expectEqual(span[index], index+1)
  }
}

suite.test("array literal as RawSpan")
.require(.stdlib_6_6).code {
  guard #available(SwiftStdlib 6.6, *) else { return }

  let span: RawSpan = [1, 2, 3, 4]
  for index in 0..<span.byteCount {
    expectEqual(Int(span.load(fromByteOffset: index, as: UInt8.self)), index+1)
  }
}

suite.test("array literal as UniqueArray")
.require(.stdlib_6_6).code {
  guard #available(SwiftStdlib 6.6, *) else { return }

  let array: UniqueArray = [1, 2, 3, 4]
  for index in array.indices {
    expectEqual(array[index], index+1)
  }
}
