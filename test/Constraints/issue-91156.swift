// rdar://183793871 (https://github.com/swiftlang/swift/issues/91156)
// RUN: %target-typecheck-verify-swift -solver-disable-short-conversions
// RUN: %target-typecheck-verify-swift -solver-enable-short-conversions

struct Job {
  var partSize: Int?
}

func check(_ job: Job?) {
  let x: Int64? = job?.partSize // expected-error {{cannot assign value of type 'Int?' to type 'Int64?'}}
  // expected-note@-1 {{arguments to generic parameter 'Wrapped' ('Int' and 'Int64') are expected to be equal}}
  _ = x

  var y: Int64?
  y = job?.partSize // expected-error {{cannot assign value of type 'Int?' to type 'Int64?'}}
  // expected-note@-1 {{arguments to generic parameter 'Wrapped' ('Int' and 'Int64') are expected to be equal}}
  _ = y

  let _: Int? = job?.partSize
}

func control(_ job: Job) {
  let _: Int64? = job.partSize // expected-error {{cannot assign value of type 'Int?' to type 'Int64?'}}
  // expected-note@-1 {{arguments to generic parameter 'Wrapped' ('Int' and 'Int64') are expected to be equal}}
}

func result(_ job: Job?) -> Int64? {
  return job?.partSize // expected-error {{cannot convert return expression of type 'Int?' to return type 'Int64?'}}
  // expected-note@-1 {{arguments to generic parameter 'Wrapped' ('Int' and 'Int64') are expected to be equal}}
}
