// {"frontendArgs":["-emit-sil","-primary-file"],"kind":"custom","signature":"(anonymous namespace)::EagerSpecializerTransform::run()","signatureAssert":"Assertion failed: (success), function run","signatureNext":"SILPassManager::runPassOnFunction","splits":[71]}
// RUN: %empty-directory(%t)
// RUN: split-file %s %t
// RUN: %target-swift-frontend -emit-sil -verify -primary-file %t/main.swift %t/x1.swift -o /dev/null
// RUN: %target-swift-frontend -emit-sil -O -verify -primary-file %t/main.swift %t/x1.swift -o /dev/null
// RUN: %target-swift-frontend -emit-sil -O -wmo %t/main.swift %t/x1.swift | %FileCheck %t/x1.swift
//--- main.swift
@_specialize(exported:true,target:f,where T == Int) func g<T>(_: T) { // expected-error {{cannot export a specialization of 'f' because its body is not available in this compilation unit}}
}

// A non-exported specialization is just skipped.
@_specialize(target:f,where T == Float) func h<T>(_: T) {
}
//--- x1.swift
// CHECK-LABEL: sil {{.*}}@$s4main1fyyxlFSi_Ts5 : $@convention(thin) (Int) -> ()
func f<T>(_: T) {
}
