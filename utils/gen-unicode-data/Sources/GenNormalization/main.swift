//===----------------------------------------------------------------------===//
//
// This source file is part of the Swift.org open source project
//
// Copyright (c) 2021 - 2025 Apple Inc. and the Swift project authors
// Licensed under Apache License v2.0 with Runtime Library Exception
//
// See https://swift.org/LICENSE.txt for license information
// See https://swift.org/CONTRIBUTORS.txt for the list of Swift project authors
//
//===----------------------------------------------------------------------===//

import GenUtils

// Main entry point into the normalization generator.
func generateNormalization(for platform: String) -> NFCStarterTable {
  var result = readFile("Input/NormalizationData.h")

  let derivedNormalizationProps = readFile("Data/17/DerivedNormalizationProps.txt")

  let unicodeData: String

  switch platform {
  case "Apple":
    unicodeData = readFile("Data/17/Apple/UnicodeData.txt")
  default:
    unicodeData = readFile("Data/17/UnicodeData.txt")
  }

  // Get all NFX_QC information and put it together with CCC info.
  var normData: [UInt32: UInt16] = [:]
  getQCData(from: derivedNormalizationProps, with: &normData)
  getCCCData(from: unicodeData, with: &normData)

  // Take the NFX_QC info and CCC and emit it as a singular "normData".
  let flattenedNormData = flatten(Array(normData))
  emitNormData(flattenedNormData, into: &result)

  // The NFC starter table is derived from the same data. It is written to its
  // own header once, below, rather than into this one.
  let nfcStarterTable = getNFCStarterTable(from: normData)

  // Get and emit decomposition data.
  let decompData = getDecompData(from: unicodeData)
  let decompMph = mph(for: decompData.map { UInt64($0.0) })
  emitDecomp(decompMph, decompData, into: &result)

  // Get and emit composition data. (Remove composition exclusions)
  let compExclusions = getCompExclusions(from: derivedNormalizationProps)
  let filteredDecomp = decompData.filter { (scalar, _) in
    !compExclusions.contains {
      $0.contains(scalar)
    }
  }
  let compMph = mph(for: Array(Set(filteredDecomp.map { UInt64($0.1[1]) })))
  emitComp(compMph, filteredDecomp, into: &result)

  result += """
  #endif // #ifndef NORMALIZATION_DATA_H

  """

  // Finally, write it out.
  write(result, to: "Output/\(platform)/NormalizationData.h")

  return nfcStarterTable
}

var nfcStarterTables: [NFCStarterTable] = []
for platform in ["Common", "Apple"] {
  nfcStarterTables.append(generateNormalization(for: platform))
}

// The platforms only differ in private use scalars' names, so there is one
// table for both. Make sure that stays true.
guard nfcStarterTables[0].blockIndices == nfcStarterTables[1].blockIndices,
      nfcStarterTables[0].blocks == nfcStarterTables[1].blocks
else {
  fatalError("The Common and Apple NFC starter tables differ.")
}

var nfcStarterResult = readFile("Input/NFCStarterData.h")
emitNFCStarterData(nfcStarterTables[0], into: &nfcStarterResult)
nfcStarterResult += """
#endif // #ifndef NFC_STARTER_DATA_H

"""
write(nfcStarterResult, to: "Output/Common/NFCStarterData.h")
