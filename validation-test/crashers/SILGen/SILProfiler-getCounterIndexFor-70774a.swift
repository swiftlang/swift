// {"extraArgs":["-enable-library-evolution","-experimental-skip-non-inlinable-function-bodies","-experimental-lazy-typecheck","-profile-generate"],"kind":"emit-silgen","signature":"swift::SILProfiler::getCounterIndexFor(swift::ProfileCounterRef)","signatureAssert":"Assertion failed: (result != RegionCounterMap.end()), function getCounterIndexFor","signatureNext":"Lowering::SILGenFunction::emitProfilerIncrement"}
// RUN: not --crash %target-swift-frontend -emit-silgen -o /dev/null -enable-library-evolution -experimental-skip-non-inlinable-function-bodies -experimental-lazy-typecheck -profile-generate %s
// REQUIRES: OS=macosx
public struct a {
  @backDeployed(before: macOS 52.1) public init(copy: a) {
    self = copy
  }
}
