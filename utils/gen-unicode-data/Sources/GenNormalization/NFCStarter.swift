//===----------------------------------------------------------------------===//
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

import GenUtils

// The NFC starter table covers all of Unicode in two levels. The scalars are
// split into deduplicated blocks of 1024, with 16 UInt64s for each block. The
// first level maps a scalar's block to the index of its bitmap data in
// the second level.
let scalarCount = 0x11_0000
let nfcStarterBlockScalarCount = 1024
let nfcStarterWordsPerBlock = nfcStarterBlockScalarCount / 64

struct NFCStarterTable {
  var blockIndices: [UInt16]
  var blocks: [UInt64]

  var blockCount: Int { blocks.count / nfcStarterWordsPerBlock }
}

// Given the packed normalization data, return a two-level table indicating
// which scalars are NFC starters.
//
// A scalar is considered an NFC starter when its NFC_QC value (bits 1 and 2)
// is equal to YES (0) and its canonical combining class (bits 3+) are zero.
func getNFCStarterTable(from normData: [UInt32: UInt16]) -> NFCStarterTable {
  var blockIndices: [UInt16] = []
  var blocks: [UInt64] = []
  var seen: [[UInt64]: UInt16] = [:]

  for block in 0 ..< scalarCount / nfcStarterBlockScalarCount {
    var words: [UInt64] = Array(repeating: 0, count: nfcStarterWordsPerBlock)

    for offset in 0 ..< nfcStarterBlockScalarCount {
      let scalar = UInt32(block * nfcStarterBlockScalarCount + offset)

      // Skip the surrogate pair range.
      if (0xD800 ... 0xDFFF).contains(scalar) {
        continue
      }

      let value = normData[scalar, default: 0]
      let ccc = value &>> 3
      let isNFCQC = value & 0x6 == 0
      let isStarter = isNFCQC && ccc == 0

      if isStarter {
        words[offset / 64] |= 1 << UInt64(offset % 64)
      }
    }

    // Re-use index for a previously found block, or give a new block its own index.
    if let existing = seen[words] {
      blockIndices.append(existing)
    } else {
      let index = UInt16(seen.count)
      blockIndices.append(index)
      blocks.append(contentsOf: words)
      seen[words] = index
    }
  }

  return NFCStarterTable(blockIndices: blockIndices, blocks: blocks)
}

func emitNFCStarterData(_ table: NFCStarterTable, into result: inout String) {
  precondition(
    table.blockCount <= 256,
    "NFC starter block indices no longer fit in a UInt8."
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
