// RUN: %target-typecheck-verify-swift -solver-scope-threshold=50000
// REQUIRES: tools-release,no_asan

// Invalid expression: Missing force of optional result of dictionary lookup.
func rdar19368383(d: [String : String]) -> [String] {
  var r = [String]()
  r += [ // expected-error {{reasonable time}}
    "1" + d["2"] + "3",
    // expected-note@-1 {{possible cause: value of optional type 'String?' must be unwrapped to a value of type 'String'}}
    // expected-note@-2 {{coalesce using '??' to provide a default when the optional value contains 'nil'}}
    // expected-note@-3 {{force-unwrap using '!' to abort execution if the optional value contains 'nil'}}
    "1" + d["2"] + "3",
    "1" + d["2"] + "3",
    "1" + d["2"] + "3",
    "1" + d["2"] + "3",
    "1" + d["2"] + "3",
  ]
  return r
}
