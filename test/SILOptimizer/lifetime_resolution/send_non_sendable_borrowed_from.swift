// RUN: %target-swift-frontend -emit-sil -enable-lifetime-resolution -sil-verify-all -verify \
// RUN:   -swift-version 6 -module-name main %s -o /dev/null

// Copy sinking forms a guaranteed phi, which region analysis then sees as a borrowed_from.

struct Name {
  var s: String
}

func pick(_ flag: Bool?, _ a: [Name], _ b: [Name]) -> [Name]? {
  flag.map {
    $0 ? a : b
  }
}
// RUN: %target-swift-frontend -enable-sil-opaque-values -emit-sil -enable-lifetime-resolution -sil-verify-all -verify -swift-version 6 -module-name main %s -o /dev/null
