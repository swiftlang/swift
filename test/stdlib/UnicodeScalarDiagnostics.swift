// RUN: %target-typecheck-verify-swift -verify-ignore-unrelated

// FIXME: The clarity of these diagnostics could be improved.
// <rdar://problem/29912193>

func isString(_ s: inout String) {}

func test_UnicodeScalarDoesNotImplementArithmetic(_ us: UnicodeScalar, i: Int) {
  var a1 = "a" + "b" // OK
  isString(&a1)
  // We don't check for the overload choices list on the overload note match because they may change on different platforms. 
  let a2 = "a" - "b" // expected-error {{binary operator '-' cannot be applied to two 'String' operands}}
  let a3 = "a" * "b" // expected-error {{binary operator '*' cannot be applied to two 'String' operands}}
  let a4 = "a" / "b" // expected-error {{binary operator '/' cannot be applied to two 'String' operands}}

  let b1 = us + us // expected-error {{binary operator '+' cannot be applied to two 'UnicodeScalar' (aka 'Unicode.Scalar') operands}}
  let b2 = us - us // expected-error {{binary operator '-' cannot be applied to two 'UnicodeScalar' (aka 'Unicode.Scalar') operands}}
  let b3 = us * us // expected-error {{binary operator '*' cannot be applied to two 'UnicodeScalar' (aka 'Unicode.Scalar') operands}}
  // DurationProtocol is a near miss here
  let b4 = us / us // expected-error {{referencing operator function '/' on 'DurationProtocol' requires that 'UnicodeScalar' (aka 'Unicode.Scalar') conform to 'DurationProtocol'}}

  let c1 = us + i // expected-error {{cannot convert between 'UnicodeScalar' (aka 'Unicode.Scalar') as argument #1 and 'Int' as argument #2}}
  let c2 = us - i // expected-error {{cannot convert between 'UnicodeScalar' (aka 'Unicode.Scalar') as argument #1 and 'Int' as argument #2}}
  let c3 = us * i
  // expected-error@-1 {{cannot convert between 'UnicodeScalar' (aka 'Unicode.Scalar') as argument #1 and 'Int' as argument #2}}
  let c4 = us / i
  // expected-error@-1 {{cannot convert between 'UnicodeScalar' (aka 'Unicode.Scalar') as argument #1 and 'Int' as argument #2}}

  let d1 = i + us // expected-error {{cannot convert between 'Int' as argument #1 and 'UnicodeScalar' (aka 'Unicode.Scalar') as argument #2}}
  let d2 = i - us // expected-error {{cannot convert between 'Int' as argument #1 and 'UnicodeScalar' (aka 'Unicode.Scalar') as argument #2}}
  let d3 = i * us // expected-error {{cannot convert between 'Int' as argument #1 and 'UnicodeScalar' (aka 'Unicode.Scalar') as argument #2}}
  let d4 = i / us // expected-error {{cannot convert between 'Int' as argument #1 and 'UnicodeScalar' (aka 'Unicode.Scalar') as argument #2}}
}

