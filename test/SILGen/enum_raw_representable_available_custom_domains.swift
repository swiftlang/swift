// DEFINE: %{args} = \
// DEFINE:   -module-name main \
// DEFINE:   -enable-experimental-feature CustomAvailability \
// DEFINE:   -define-enabled-availability-domain EnabledDomain \
// DEFINE:   -define-disabled-availability-domain DisabledDomain \
// DEFINE:   -define-dynamic-availability-domain DynamicDomain \
// DEFINE:   -define-dynamic-versioned-availability-domain VersionedDomain=versioned_domain_is_available \
// DEFINE:   -define-dynamic-availability-domain DynamicDomainWithPredicate=dynamic_domain_is_available

// RUN: %target-swift-emit-sil -sil-verify-all -o /dev/null -enable-sil-opaque-values %s -verify -Onone %{args}
// RUN: %target-swift-emit-sil %s -verify -Onone %{args} > %t.sil
// RUN: %FileCheck %s < %t.sil
// RUN: %FileCheck %s --check-prefix=NEGATIVE < %t.sil
// RUN: %FileCheck %s --check-prefix=QUERY < %t.sil

// REQUIRES: swift_feature_CustomAvailability

// The derived members of a raw representable enum must not mention a case that
// can never be reached at runtime, even when optimizations are disabled.
// Otherwise the raw values of the cases that a disabled domain hides would be
// recoverable from the binary. No case below shares a name with another as a
// substring, so that each check below matches exactly one case.

public enum E: String {
  case alwaysAvailable

  @available(EnabledDomain)
  case introducedByEnabled

  @available(EnabledDomain, unavailable)
  case hiddenByEnabled

  @available(DisabledDomain)
  case introducedByDisabled

  @available(DisabledDomain, unavailable)
  case hiddenByDisabled

  @available(DynamicDomain)
  case introducedByDynamic

  @available(DynamicDomain, unavailable)
  case hiddenByDynamic

  @available(VersionedDomain 42.0)
  case introducedByVersioned

  @available(DynamicDomainWithPredicate)
  case introducedByDynamicWithPredicate
}

// The reachable cases keep their raw values. A case that a dynamic domain
// restricts is reachable, because the domain may be enabled at runtime.

// CHECK-DAG: string_literal utf8 "alwaysAvailable"
// CHECK-DAG: string_literal utf8 "introducedByEnabled"
// CHECK-DAG: string_literal utf8 "hiddenByDisabled"
// CHECK-DAG: string_literal utf8 "introducedByDynamic"
// CHECK-DAG: string_literal utf8 "hiddenByDynamic"
// CHECK-DAG: string_literal utf8 "introducedByVersioned"
// CHECK-DAG: string_literal utf8 "introducedByDynamicWithPredicate"

// A case that a versioned domain or a dynamic domain with a predicate
// introduces is guarded by a call to the domain's predicate. The major version
// of the versioned domain is distinct from every other integer in the function,
// because on 32-bit targets `Int` is also built from a `Builtin.Int32` literal.

// QUERY-LABEL: sil {{.*}}@$s4main1EO8rawValueACSgSS_tcfC :
// QUERY:         [[MAJOR:%.*]] = integer_literal $Builtin.Int32, 42
// QUERY-NEXT:    [[MAJOR_U32:%.*]] = struct $UInt32 ([[MAJOR]])
// QUERY:         [[FN:%.*]] = function_ref @versioned_domain_is_available : $@convention(c) (UInt32, UInt32, UInt32) -> Int32
// QUERY:         apply [[FN]]([[MAJOR_U32]],
// QUERY:         [[DYNAMIC_FN:%.*]] = function_ref @dynamic_domain_is_available : $@convention(c) () -> Int32
// QUERY:         apply [[DYNAMIC_FN]]()
// QUERY:       } // end sil function '$s4main1EO8rawValueACSgSS_tcfC'

// A case that an enabled domain marks unavailable, and a case that only a
// disabled domain introduces, can never be reached. Neither the raw value nor a
// reference to the case may appear in any function. The label below skips the
// declaration listing that precedes the functions, which names every case.

// NEGATIVE-LABEL: sil @main :
// NEGATIVE-NOT: hiddenByEnabled
// NEGATIVE-NOT: introducedByDisabled
