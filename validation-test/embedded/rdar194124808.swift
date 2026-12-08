// RUN: %target-swift-frontend -emit-ir -g -O -enable-experimental-feature Embedded -wmo %s -o /dev/null

// REQUIRES: swift_feature_Embedded
// REQUIRES: optimized_stdlib

// A debug variable without a location (the `index` argument of Slice's
// synthesized read accessor) keeps it through serialization.

public func f(_ a: RangeSet<Int>, _ b: RangeSet<Int>) -> Bool {
  a.isStrictSubset(of: b)
}
