//===----------------------------------------------------------------------===//
//
// This source file is part of the Swift.org open source project
//
// Copyright (c) 2025 Apple Inc. and the Swift project authors
// Licensed under Apache License v2.0 with Runtime Library Exception
//
// See https://swift.org/LICENSE.txt for license information
// See https://swift.org/CONTRIBUTORS.txt for the list of Swift project authors
//
//===----------------------------------------------------------------------===//

import GenUtils

// The NFC starter table covers all of Unicode in two levels. The scalars are
// split into blocks of 1024, each block's bits are 16 words, and identical
// blocks are stored once: the first level maps a scalar's block number
// (`scalar >> 10`) to the index of its stored block, and the second level is
// the stored blocks.
let nfcStarterScalarCount = 0x11_0000
let nfcStarterBlockScalarCount = 1024
let nfcStarterWordsPerBlock = nfcStarterBlockScalarCount / 64

struct NFCStarterTable {
  var blockIndices: [UInt16]
  var blocks: [UInt64]

  var blockCount: Int { blocks.count / nfcStarterWordsPerBlock }
}

// Given the packed normalization data (CCC in the bits from 3 up, NFC_QC in
// bits 1-2, NFD_QC in bit 0; absent scalars are all zero), build a table with
// one bit per scalar, set when the scalar is an NFC starter: it has a canonical
// combining class of 0 and an NFC_QC value of Yes.
//
// This is exactly the question `Unicode.Scalar._isNFCStarter` asks, and the
// first question the NFC quick check asks of every scalar, so a table lets
// both answer it with inline loads instead of a call into the runtime.
//
// The NFD_QC bit is deliberately ignored. The surrogate code points are not
// scalars and are never set.
func getNFCStarterTable(from normData: [UInt32: UInt16]) -> NFCStarterTable {
  var blockIndices: [UInt16] = []
  var blocks: [UInt64] = []
  var seen: [[UInt64]: UInt16] = [:]

  for block in 0 ..< nfcStarterScalarCount / nfcStarterBlockScalarCount {
    var words = [UInt64](repeating: 0, count: nfcStarterWordsPerBlock)

    for offset in 0 ..< nfcStarterBlockScalarCount {
      let scalar = UInt32(block * nfcStarterBlockScalarCount + offset)

      guard !(0xD800 ... 0xDFFF).contains(scalar) else {
        continue
      }

      let value = normData[scalar, default: 0]
      let isStarter = (value & ~(1 << 0)) == 0

      if isStarter {
        words[offset / 64] |= 1 << UInt64(offset % 64)
      }
    }

    // Blocks are numbered in order of first appearance, so the output does not
    // depend on hash ordering.
    if let existing = seen[words] {
      blockIndices.append(existing)
    } else {
      let index = UInt16(seen.count)
      seen[words] = index
      blocks += words
      blockIndices.append(index)
    }
  }

  return NFCStarterTable(blockIndices: blockIndices, blocks: blocks)
}

func emitNFCStarterData(_ table: NFCStarterTable, into result: inout String) {
  // The indices fit in a byte as long as there are at most 256 distinct blocks.
  precondition(
    table.blockCount <= 256,
    "NFC starter block indices no longer fit in a byte"
  )

  emitCollection(
    table.blockIndices.map { UInt8($0) },
    name: "_swift_stdlib_nfcStarterBlockIndices",
    into: &result
  )

  emitCollection(
    table.blocks,
    name: "_swift_stdlib_nfcStarterBlocks",
    into: &result
  )
}
