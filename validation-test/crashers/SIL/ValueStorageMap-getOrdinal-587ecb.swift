// {"extraArgs":["-enable-sil-opaque-values"],"kind":"emit-sil","signature":"swift::ValueStorageMap::getOrdinal(swift::SILValue) const","signatureAssert":"Assertion failed: (hashIter != valueHashMap.end() && \"Missing SILValue\"), function getOrdinal","signatureNext":"lowerAddress"}
// RUN: not --crash %target-swift-frontend -emit-sil -o /dev/null -enable-sil-opaque-values %s
// REQUIRES: OS=macosx
// REQUIRES: objc_interop
import Foundation
class a {
  @objc func b() async -> (Any, Int) {
  }
}
