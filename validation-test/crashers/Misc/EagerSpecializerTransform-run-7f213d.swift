// {"frontendArgs":["-emit-sil","-primary-file"],"kind":"custom","signature":"(anonymous namespace)::EagerSpecializerTransform::run()","signatureAssert":"Assertion failed: (success), function run","signatureNext":"SILPassManager::runPassOnFunction","splits":[71]}
// RUN: %empty-directory(%t)
// RUN: split-file %s %t
// RUN: not --crash %target-swift-frontend -emit-sil -primary-file %t/main.swift %t/x1.swift
//--- main.swift
@_specialize(exported:true,target:f,where T == Int) func g<T>(_: T) {
}
//--- x1.swift
func f<T>(_: T) {
}
