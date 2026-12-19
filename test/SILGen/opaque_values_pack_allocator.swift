// RUN: %target-swift-emit-silgen -enable-sil-opaque-values -module-name main -target %target-swift-5.9-abi-triple %s | %FileCheck %s
// RUN: %target-swift-frontend -emit-sil -enable-sil-opaque-values -sil-verify-all -module-name main -target %target-swift-5.9-abi-triple %s -o /dev/null

// A class allocator forwards a parameter whose type contains a pack by address.

public struct M<each T> {
  var t: (repeat each T)
}

public class K {}

public class C<each T> {
  // CHECK-LABEL: sil [serialized] [exact_self_class] [ossa] [opaque] @$s4main1CC1mACyxxQp_QPGAA1MVyxxQp_QPG_tcfC :
  // CHECK:       bb0([[M:%.*]] : $*M<repeat each T>, {{%.*}} : $@thick C<repeat each T>.Type):
  // CHECK:         apply {{%.*}}<Pack{repeat each T}>([[M]], {{%.*}})
  // CHECK-LABEL: } // end sil function '$s4main1CC1mACyxxQp_QPGAA1MVyxxQp_QPG_tcfC'
  public init(m: M<repeat each T>) {}

  // CHECK-LABEL: sil [serialized] [exact_self_class] [ossa] [opaque] @$s4main1CC1k1mACyxxQp_QPGAA1KC_AA1MVyxxQp_QPGSgtcfC :
  // CHECK:       bb0([[K:%.*]] : @owned $K, [[M:%.*]] : $*Optional<M<repeat each T>>, {{%.*}} : $@thick C<repeat each T>.Type):
  // CHECK:         apply {{%.*}}<Pack{repeat each T}>([[K]], [[M]], {{%.*}})
  // CHECK-LABEL: } // end sil function '$s4main1CC1k1mACyxxQp_QPGAA1KC_AA1MVyxxQp_QPGSgtcfC'
  public init(k: K, m: M<repeat each T>?) {}
}
