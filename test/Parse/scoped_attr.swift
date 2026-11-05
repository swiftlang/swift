// RUN: %empty-directory(%t)
// RUN: split-file %s %t
// RUN: %target-swift-frontend -typecheck -verify %t/types.swift %t/valid.swift -enable-experimental-feature ScopeRestrictions -enable-experimental-feature ParserValidation -verify-additional-prefix on-
// RUN: %target-swift-frontend -typecheck -verify %t/types.swift %t/valid.swift -verify-additional-prefix off-
// RUN: %target-swift-frontend -typecheck -verify %t/types.swift %t/feature_off.swift

// REQUIRES: swift_feature_ScopeRestrictions
// REQUIRES: swift_feature_ParserValidation

//--- types.swift

struct S {}
enum NE: ~Escapable {}
struct Pair {}
struct Box<T> { var value: T }

//--- valid.swift

// MARK: - Scope forms

func named(a: Int, b: @_scoped(a) S) {}
// expected-off-error@-1:24{{'@_scoped' attribute is only valid when experimental feature ScopeRestrictions is enabled}}

func accessScope(a: inout Int, b: @_scoped(&a) S) {}
// expected-off-error@-1:36{{'@_scoped' attribute is only valid when experimental feature ScopeRestrictions is enabled}}

extension S {
  func selfAccessScope(b: @_scoped(&self) S) {}
  // expected-off-error@-1:28{{'@_scoped' attribute is only valid when experimental feature ScopeRestrictions is enabled}}
  func selfValueScope(b: @_scoped(self) S) {}
  // expected-off-error@-1:27{{'@_scoped' attribute is only valid when experimental feature ScopeRestrictions is enabled}}
}

func immortal(b: @_scoped(immortal) S) {}
// expected-off-error@-1:19{{'@_scoped' attribute is only valid when experimental feature ScopeRestrictions is enabled}}

// A label is never a dependency, even when spelled 'immortal'.
func immortalLabel(a: Int, p: @_scoped(immortal: a) Pair) {}
// expected-off-error@-1:32{{'@_scoped' attribute is only valid when experimental feature ScopeRestrictions is enabled}}

func labelled(a: Int, b: Int, p: @_scoped(left: a, right: b) Pair) {}
// expected-off-error@-1:35{{'@_scoped' attribute is only valid when experimental feature ScopeRestrictions is enabled}}
func labelledAccessScopes(a: inout Int, b: inout Int,
                          p: @_scoped(left: &a, right: &b) Pair) {}
                          // expected-off-error@-1:31{{'@_scoped' attribute is only valid when experimental feature ScopeRestrictions is enabled}}
func labelledMixed(a: Int, b: inout Int, p: @_scoped(left: a, right: &b) Pair) {}
// expected-off-error@-1:46{{'@_scoped' attribute is only valid when experimental feature ScopeRestrictions is enabled}}

func unlabelledList(a: Int, b: Int, p: @_scoped(a, b) Pair) {}
// expected-off-error@-1:41{{'@_scoped' attribute is only valid when experimental feature ScopeRestrictions is enabled}}

// MARK: - Positions

func resultPosition(a: Int) -> @_scoped(a) S { S() }
// expected-off-error@-1:33{{'@_scoped' attribute is only valid when experimental feature ScopeRestrictions is enabled}}

func genericArgumentPosition(a: Int, b: Box<@_scoped(a) S>) {}
// expected-off-error@-1:46{{'@_scoped' attribute is only valid when experimental feature ScopeRestrictions is enabled}}
// expected-on-error@-2:46{{'@_scoped' is not supported here}}

func functionTypeParameterPosition(a: Int, body: (@_scoped(a) S) -> Void) {}
// expected-off-error@-1:52{{'@_scoped' attribute is only valid when experimental feature ScopeRestrictions is enabled}}

func functionTypeResultPosition(a: Int, body: () -> @_scoped(a) S) {}
// expected-off-error@-1:54{{'@_scoped' attribute is only valid when experimental feature ScopeRestrictions is enabled}}

func tuplePosition(a: Int, b: (@_scoped(a) S, Int)) {}
// expected-off-error@-1:33{{'@_scoped' attribute is only valid when experimental feature ScopeRestrictions is enabled}}
// expected-on-error@-2:33{{'@_scoped' is not supported here}}

func variadicPosition(a: Int, b: @_scoped(a) S...) {}
// expected-off-error@-1:35{{'@_scoped' attribute is only valid when experimental feature ScopeRestrictions is enabled}}
// expected-on-error@-2:35{{'@_scoped' is not supported here}}

func optionalSugarPosition(a: Int, b: (@_scoped(a) S)?) {}
// expected-off-error@-1:41{{'@_scoped' attribute is only valid when experimental feature ScopeRestrictions is enabled}}
// expected-on-error@-2:41{{'@_scoped' is not supported here}}

typealias ScopedAlias = @_scoped(immortal) S
// expected-off-error@-1:26{{'@_scoped' attribute is only valid when experimental feature ScopeRestrictions is enabled}}
// expected-on-error@-2:26{{'@_scoped' is not supported here}}

struct StoredProperties {
  var member: @_scoped(immortal) S
  // expected-off-error@-1:16{{'@_scoped' attribute is only valid when experimental feature ScopeRestrictions is enabled}}
  // expected-on-error@-2:16{{'@_scoped' is not supported here}}
  subscript(i: Int) -> @_scoped(immortal) S { S() }
  // expected-off-error@-1:25{{'@_scoped' attribute is only valid when experimental feature ScopeRestrictions is enabled}}
  // expected-on-error@-2:25{{'@_scoped' is not supported here}}
}

func localBinding() {
  let x: @_scoped(immortal) S = S()
  // expected-off-error@-1:11{{'@_scoped' attribute is only valid when experimental feature ScopeRestrictions is enabled}}
  // expected-on-error@-2:11{{'@_scoped' is not supported here}}
  _ = x
}

// MARK: - Composition with other attributes and specifiers

func withOwnershipInout(a: Int, b: inout @_scoped(a) S) {}
// expected-off-error@-1:43{{'@_scoped' attribute is only valid when experimental feature ScopeRestrictions is enabled}}

func withOwnershipBorrowing(a: Int, b: borrowing @_scoped(a) S) {}
// expected-off-error@-1:51{{'@_scoped' attribute is only valid when experimental feature ScopeRestrictions is enabled}}

func withOwnershipConsuming(a: Int, b: consuming @_scoped(a) S) {}
// expected-off-error@-1:51{{'@_scoped' attribute is only valid when experimental feature ScopeRestrictions is enabled}}

func withEscaping(a: Int, body: @escaping @_scoped(a) () -> Void) {}
// expected-off-error@-1:44{{'@_scoped' attribute is only valid when experimental feature ScopeRestrictions is enabled}}

func withSendable(a: Int, body: @_scoped(a) @Sendable () -> Void) {}
// expected-off-error@-1:34{{'@_scoped' attribute is only valid when experimental feature ScopeRestrictions is enabled}}

// MARK: - Multiple uses

func twoIndependentUses(a: Int, b: @_scoped(a) S, c: @_scoped(a) Pair) {}
// expected-off-error@-1:37{{'@_scoped' attribute is only valid when experimental feature ScopeRestrictions is enabled}}
// expected-off-error@-2:55{{'@_scoped' attribute is only valid when experimental feature ScopeRestrictions is enabled}}

// MARK: - Speculative parsing

func speculative(a: Int) {
  _ = Box<@_scoped(a) S>.self
  // expected-off-error@-1:12{{'@_scoped' attribute is only valid when experimental feature ScopeRestrictions is enabled}}
  // expected-on-error@-2:12{{'@_scoped' is not supported here}}
  _ = { (x: S) -> @_scoped(immortal) S in x }
  // expected-off-error@-1:20{{'@_scoped' attribute is only valid when experimental feature ScopeRestrictions is enabled}}
  // expected-on-error@-2:20{{'@_scoped' is not supported here}}
}

// MARK: - Escaped identifiers

extension S {
  func escapedSelf(_ `self`: Int, b: @_scoped(`self`) S) {}
  // expected-off-error@-1:39{{'@_scoped' attribute is only valid when experimental feature ScopeRestrictions is enabled}}
}

func escapedImmortal(_ `immortal`: Int, b: @_scoped(`immortal`) S) {}
// expected-off-error@-1:45{{'@_scoped' attribute is only valid when experimental feature ScopeRestrictions is enabled}}

func escapedImmortalAccess(_ `immortal`: inout Int, b: @_scoped(&`immortal`) S) {}
// expected-off-error@-1:57{{'@_scoped' attribute is only valid when experimental feature ScopeRestrictions is enabled}}

func escapedKeyword(`default` d: Int, b: @_scoped(`default`) S) {}
// expected-off-error@-1:43{{'@_scoped' attribute is only valid when experimental feature ScopeRestrictions is enabled}}

// Keywords would be escaped when used as name of member / scope for type, so require escaping here for simplicity (unlike function labels).
func escapedLabel(a: Int, p: @_scoped(`default`: a) Pair) {}
// expected-off-error@-1:31{{'@_scoped' attribute is only valid when experimental feature ScopeRestrictions is enabled}}

// MARK: - Explicit scope parameters

@_scopeParams(a) func scopeParam(x: @_scoped(a) NE) {}
// expected-off-error@-1:2{{'@_scopeParams' attribute is only valid when experimental feature ScopeRestrictions is enabled}}
// expected-off-error@-2:38{{'@_scoped' attribute is only valid when experimental feature ScopeRestrictions is enabled}}

@_scopeParams(a, b) func scopeParamList(x: @_scoped(a) NE, y: @_scoped(b) NE) {}
// expected-off-error@-1:2{{'@_scopeParams' attribute is only valid when experimental feature ScopeRestrictions is enabled}}
// expected-off-error@-2:45{{'@_scoped' attribute is only valid when experimental feature ScopeRestrictions is enabled}}
// expected-off-error@-3:64{{'@_scoped' attribute is only valid when experimental feature ScopeRestrictions is enabled}}

struct ScopeParamInit {
  @_scopeParams(a) init(x: @_scoped(a) NE) {}
  // expected-off-error@-1:4{{'@_scopeParams' attribute is only valid when experimental feature ScopeRestrictions is enabled}}
  // expected-off-error@-2:29{{'@_scoped' attribute is only valid when experimental feature ScopeRestrictions is enabled}}
}

@_scopeParams(a) struct ScopeParamStruct {}
// expected-on-error@-1:2{{explicit scope parameters are not supported on types}}
// expected-off-error@-2:2{{'@_scopeParams' attribute is only valid when experimental feature ScopeRestrictions is enabled}}

@_scopeParams(a) enum ScopeParamEnum {}
// expected-on-error@-1:2{{explicit scope parameters are not supported on types}}
// expected-off-error@-2:2{{'@_scopeParams' attribute is only valid when experimental feature ScopeRestrictions is enabled}}

func scopeParamFunctionType(body: @_scopeParams(a) (@_scoped(a) NE) -> @_scoped(a) S) {}
// expected-off-error@-1:36{{'@_scopeParams' attribute is only valid when experimental feature ScopeRestrictions is enabled}}
// expected-off-error@-2:54{{'@_scoped' attribute is only valid when experimental feature ScopeRestrictions is enabled}}
// expected-off-error@-3:73{{'@_scoped' attribute is only valid when experimental feature ScopeRestrictions is enabled}}

func scopeParamWithOtherAttributes(body: @escaping @_scopeParams(a) @Sendable (@_scoped(a) NE) -> Void) {}
// expected-off-error@-1:53{{'@_scopeParams' attribute is only valid when experimental feature ScopeRestrictions is enabled}}
// expected-off-error@-2:81{{'@_scoped' attribute is only valid when experimental feature ScopeRestrictions is enabled}}

typealias ScopeParamAlias = @_scopeParams(a) () -> Void
// expected-on-error@-1:30{{'@_scopeParams' is not supported here}}
// expected-off-error@-2:30{{'@_scopeParams' attribute is only valid when experimental feature ScopeRestrictions is enabled}}

func speculativeScopeParams() {
  _ = Box<@_scopeParams(a) () -> Void>.self
  // expected-on-error@-1:12{{'@_scopeParams' is not supported here}}
  // expected-off-error@-2:12{{'@_scopeParams' attribute is only valid when experimental feature ScopeRestrictions is enabled}}
}

@_scopeParams(`immortal`) func escapedImmortalScopeParam(x: @_scoped(`immortal`) NE) {}
// expected-off-error@-1:2{{'@_scopeParams' attribute is only valid when experimental feature ScopeRestrictions is enabled}}
// expected-off-error@-2:62{{'@_scoped' attribute is only valid when experimental feature ScopeRestrictions is enabled}}

@_scopeParams(`default`) func escapedKeywordScopeParam(x: @_scoped(`default`) NE) {}
// expected-off-error@-1:2{{'@_scopeParams' attribute is only valid when experimental feature ScopeRestrictions is enabled}}
// expected-off-error@-2:60{{'@_scoped' attribute is only valid when experimental feature ScopeRestrictions is enabled}}

// MARK: - Access scopes

@_scopeParams(s)
func longer(_ a: borrowing @_accessScope(s) Pair,
            _ b: borrowing @_accessScope(s) Pair) -> @_scoped(s) NE { fatalError() }
// expected-off-error@-3:2{{'@_scopeParams' attribute is only valid when experimental feature ScopeRestrictions is enabled}}
// expected-off-error@-3:29{{'@_accessScope' attribute is only valid when experimental feature ScopeRestrictions is enabled}}
// expected-off-error@-3:29{{'@_accessScope' attribute is only valid when experimental feature ScopeRestrictions is enabled}}
// expected-off-error@-4:55{{'@_scoped' attribute is only valid when experimental feature ScopeRestrictions is enabled}}
// expected-off-error@-5:66{{a function cannot return a non-'Escapable' result}}

func accessScopeInout(a: inout Int, body: (inout @_accessScope(&a) Int) -> Void) {}
// expected-off-error@-1:51{{'@_accessScope' attribute is only valid when experimental feature ScopeRestrictions is enabled}}

extension S {
  func visit(_ visitor: (borrowing @_accessScope(&self) Pair) -> Void) {}
  // expected-off-error@-1:37{{'@_accessScope' attribute is only valid when experimental feature ScopeRestrictions is enabled}}
}

//--- feature_off.swift

func stillResolves(a: Int, b: @_scoped(a) S) {}
// expected-error@-1:32{{'@_scoped' attribute is only valid when experimental feature ScopeRestrictions is enabled}}
func useStillResolves() {
  let _: Int = stillResolves
  // expected-error@-1:16{{cannot convert value of type '(Int, S) -> ()' to specified type 'Int'}}
}

func scopeParamsStillResolve(body: @_scopeParams(a) (Int) -> S) {
// expected-error@-1:37{{'@_scopeParams' attribute is only valid when experimental feature ScopeRestrictions is enabled}}
  let _: Int = body
  // expected-error@-1:16{{cannot convert value of type '(Int) -> S' to specified type 'Int'}}
}
