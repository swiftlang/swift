// {"extraArgs":["-enable-library-evolution"],"kind":"emit-sil","original":"fb6c31ff","signature":"swift::FieldSensitiveMultiDefPrunedLiveRange::findBoundariesInBlock(swift::SILBasicBlock*, unsigned int, bool, swift::FieldSensitivePrunedLivenessBoundary&) const","signatureAssert":"Assertion failed: ((isLiveOut || prevCount < boundary.getNumLastUsersAndDeadDefs(bitNo)) && \"findBoundariesInBlock must be called on a live block\"), function findBoundariesInBlock","signatureNext":"FieldSensitivePrunedLiveRange::computeBoundary"}
// RUN: not --crash %target-swift-frontend -emit-sil -enable-library-evolution %s
public struct a: ~Copyable {
  var b: Int
  var c: String
}
func d<e>(
  _: () throws(e) -> Int
) throws -> a {
}
func f<e>(
  i: () throws(e) -> Int
) throws {
  var h = try d(i)
  let g = h.b
  h.b = g
}
