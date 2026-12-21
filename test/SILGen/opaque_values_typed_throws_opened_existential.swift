// RUN: %target-swift-emit-silgen -Xllvm -sil-print-types -swift-version 6 -enable-sil-opaque-values %s | %FileCheck %s --check-prefix=OV
// RUN: %target-swift-emit-silgen -Xllvm -sil-print-types -swift-version 6 %s | %FileCheck %s --check-prefix=ADDR
// RUN: %target-swift-emit-sil -sil-verify-all -swift-version 6 -enable-sil-opaque-values %s -o /dev/null

// With opaque values a result is a direct value, also when its type is an
// opened existential that conforms to Error; only a parameter of such a type
// stays an address. A typed error is such a result: the error block argument of
// the try_apply is an owned object, as it is when the callee is a plain generic.
// An ordinary result is a direct value too.

protocol P<Subject> {
  associatedtype Subject
  associatedtype Failure: Error
  func update(subject: inout Subject) throws(Failure)
}

// OV-LABEL: sil hidden [ossa] [opaque] @$s{{.*}}callThroughAnyP{{.*}} :
// OV:         try_apply {{%[0-9]+}}<@opened({{.*}}, any P<T>) Self>({{.*}}) : {{.*}} -> @error_indirect τ_0_0.Failure, normal [[NORMAL:bb[0-9]+]], error [[ERROR:bb[0-9]+]]
// OV:       [[ERROR]]([[FAILURE:%[0-9]+]] : @owned $(@opened({{.*}}, any P<T>) Self).Failure):
// OV:         [[BOX:%[0-9]+]] = alloc_existential_box $any Error, $(@opened({{.*}}, any P<T>) Self).Failure
// OV:         [[PROJECTION:%[0-9]+]] = project_existential_box $(@opened({{.*}}, any P<T>) Self).Failure in [[BOX]]
// OV:         store [[FAILURE]] to [init] [[PROJECTION]]
// OV:       } // end sil function

// ADDR-LABEL: sil hidden [ossa] @$s{{.*}}callThroughAnyP{{.*}} :
// ADDR:         [[ERRORBUF:%[0-9]+]] = alloc_stack $(@opened({{.*}}, any P<T>) Self).Failure
// ADDR:         try_apply {{%[0-9]+}}<@opened({{.*}}, any P<T>) Self>([[ERRORBUF]], {{.*}}) : {{.*}} -> @error_indirect τ_0_0.Failure
// ADDR:       } // end sil function
func callThroughAnyP<T>(_ p: any P<T>, _ t: inout T) throws {
  try p.update(subject: &t)
}

// The error type is the opened `any Error` itself.
func rethrow<E: Error>(_ e: E) throws(E) { throw e }

// OV-LABEL: sil hidden [ossa] [opaque] @$s{{.*}}callThroughAnyError{{.*}} :
// OV:         try_apply {{%[0-9]+}}<@opened({{.*}}, any Error) Self>({{.*}}) : {{.*}} -> @error_indirect τ_0_0, normal [[NORMAL:bb[0-9]+]], error [[ERROR:bb[0-9]+]]
// OV:       [[ERROR]]([[FAILURE:%[0-9]+]] : @owned $@opened({{.*}}, any Error) Self):
// OV:         [[BOX:%[0-9]+]] = alloc_existential_box $any Error, $@opened({{.*}}, any Error) Self
// OV:         [[PROJECTION:%[0-9]+]] = project_existential_box $@opened({{.*}}, any Error) Self in [[BOX]]
// OV:         store [[FAILURE]] to [init] [[PROJECTION]]
// OV:       } // end sil function
func callThroughAnyError(_ e: any Error) throws {
  try rethrow(e)
}

protocol Q: Error {
  func make() -> Self
}

// The opened `any Q` is a parameter, so it stays an address, but its `@out`
// result is a direct value.
//
// OV-LABEL: sil hidden [ossa] [opaque] @$s{{.*}}callMake{{.*}} :
// OV:         [[RESULT:%[0-9]+]] = apply {{%[0-9]+}}<@opened({{.*}}, any Q) Self>({{%[0-9]+}}) : {{.*}} -> @out τ_0_0
// OV:         init_existential_value [[RESULT]] : $@opened({{.*}}, any Q) Self, $@opened({{.*}}, any Q) Self, $any Q
// OV:       } // end sil function
func callMake(_ q: any Q) -> any Q {
  return q.make()
}
