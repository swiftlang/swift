// RUN: %target-typecheck-verify-swift -solver-enable-promote-supertypes

// Leaf expression patterns are matched to corresponding pieces of a switch
// subject (TODO: or ~= expression) using ~= overload resolution.
switch (1, 2.5, "three") {
case (1, _, _):
  ()
// Double is ExpressibleByIntegerLiteral
case (_, 2, _),
     (_, 2.5, _),
     (_, _, "three"):
  ()
// ~= overloaded for (Range<Int>, Int)
case (0..<10, _, _),
     (0..<10, 2.5, "three"),
     (0...9, _, _),
     (0...9, 2.5, "three"):
  ()
default:
  ()
}

switch (1, 2) {
case (var a, a): // expected-error {{cannot find 'a' in scope}}
  ()
}

// 'is' patterns can perform the same checks that 'is' expressions do.

protocol P { func p() }

class B : P { 
  init() {} 
  func p() {}
  func b() {}
}
class D : B {
  override init() { super.init() } 
  func d() {}
}
class E {
  init() {} 
  func e() {}
}

struct S : P {
  func p() {}
  func s() {}
}

// Existential-to-concrete.
var bp : P = B()
switch bp {
case is B,
     is D,
     is S:
  ()
case is E:
  ()
default:
  ()
}

switch bp {
case let b as B:
  b.b()
case let d as D:
  d.b()
  d.d()
case let s as S:
  s.s()
case let e as E:
  e.e()
default:
  ()
}

// Super-to-subclass.
var db : B = D()
switch db {
case is D:
  ()
case is E: // expected-warning {{always fails}}
  ()
default:
  ()
}

// Raise an error if pattern productions are used in expressions.
var b = var x // expected-cparser-error{{expected initial value after '='}} expected-error {{type annotation missing in pattern}} expected-cparser-error {{consecutive statements on a line must be separated by ';'}} {{8-8=;}} expected-astgen-error {{expected expression in variable}}
var c = is Int // expected-cparser-error{{expected initial value after '='}} expected-error {{expected expression}}  expected-cparser-error {{consecutive statements on a line must be separated by ';'}} {{8-8=;}} expected-astgen-error {{unexpected code 'is Int' in source file}}

// TODO: Bad recovery in these cases. Although patterns are never valid
// expr-unary productions, it would be good to parse them anyway for recovery.
//var e = 2 + var y
//var e = var y + 2

// 'E.Case' can be used in a dynamic type context as an equivalent to
// '.Case as E'.
protocol HairType {}
enum MacbookHair: HairType {
  case HairSupply(S)
}

enum iPadHair<T>: HairType {
  case HairForceOne
}

enum Watch {
  case Sport, Watch, Edition
}

let hair: HairType = MacbookHair.HairSupply(S())
switch hair {
case MacbookHair.HairSupply(let s):
  s.s()
case iPadHair<S>.HairForceOne:
  ()
case iPadHair<E>.HairForceOne:
  ()
case iPadHair.HairForceOne: // expected-error{{generic enum type 'iPadHair' is ambiguous without explicit generic parameters when matching value of type 'any HairType'}}
  ()
case Watch.Edition: // expected-error {{pattern of type 'Watch' cannot match 'any HairType'}}
  ()
case .HairForceOne: // expected-error{{type 'any HairType' has no member 'HairForceOne'}}
  ()
default:
  break
}


// <rdar://problem/19382878> Introduce new x? pattern
switch Optional(42) {
case let x?: break // expected-warning{{immutable value 'x' was never used; consider replacing with '_' or removing it}} {{10-11=_}}
case nil: break
}

// https://github.com/apple/swift/issues/44675
func f_44675(x: Int?) {
    // nil literals should still work when wrapped in parentheses
    switch x {
    case (nil): break
    case _?: break
    }
    switch x {
    case ((nil)): break
    case _?: break
    }
    switch (x, x) {
    case ((nil), _): break
    case (_?, _): break
    }
}

// Test x???? patterns.
switch (nil as Int???) {
case let x???: print(x, terminator: "")
case let x??: print(x as Any, terminator: "")
case let x?: print(x as Any, terminator: "")
case 4???: break
case nil??: break // expected-warning {{case is already handled by previous patterns; consider removing it}}
case nil?: break // expected-warning {{case is already handled by previous patterns; consider removing it}}
default: break
}

switch ("foo" as String?) {
case "what": break
default: break
}


// Test some value patterns.
let x : Int?

extension Int {
  func method() -> Int { return 42 }
}

func ~= <T : Equatable>(lhs: T?, rhs: T?) -> Bool {
  return lhs == rhs
}

switch 4 as Int? {
case x?.method(): break // match value
default: break
}

switch 4 {
case x ?? 42: break // match value
default: break
}

for (var x) in 0...100 {} // expected-warning{{variable 'x' was never used; consider replacing with '_' or removing it}}
for var x in 0...100 {}  // rdar://20167543 expected-warning{{variable 'x' was never used; consider replacing with '_' or removing it}}
for (let x) in 0...100 { _ = x} // expected-error {{'let' pattern cannot appear nested in an already immutable context}}

var (let y) = 42  // expected-error {{'let' cannot appear nested inside another 'var' or 'let' pattern}}
let (var z) = 42  // expected-error {{'var' cannot appear nested inside another 'var' or 'let' pattern}}


// Crash when re-typechecking EnumElementPattern.
// FIXME: This should actually type-check -- the diagnostics are bogus. But
// at least we don't crash anymore.

protocol PP {
  associatedtype E
}

struct A<T> : PP {
  typealias E = T
}

extension PP {
  func map<T>(_ f: (Self.E) -> T) -> T {}
}

enum EE {
  case A
  case B
}

func good(_ a: A<EE>) -> Int {
  return a.map {
    switch $0 {
    case .A:
      return 1
    default:
      return 2
    }
  }
}

func bad(_ a: A<EE>) {
  let _ = a.map {
    let _: EE = $0
    return 1
  }
}

func ugly(_ a: A<EE>) {
  let _ = a.map {
    switch $0 {
    case .A:
      return 1
    default:
      return 2
    }
  }
}

// https://github.com/apple/swift/issues/44666
do {
  enum E {
    case foo
  }

  let x: E?
  if case .foo = x { } // Ok
}

// Invalid 'is' pattern
class SomeClass {}
if case let doesNotExist as SomeClass:AlsoDoesNotExist {}
// expected-error@-1 {{cannot find type 'AlsoDoesNotExist' in scope}}
// expected-cparser-error@-2 {{variable binding in a condition requires an initializer}} expected-astgen-error@-2 {{expected '=' and expression in pattern matching}}

// `.foo` and `.bar(...)` pattern syntax should also be able to match
// static members as expr patterns

struct StaticMembers: Equatable {
  init() {}
  init(_: Int) {}
  init?(opt: Int) {}
  static var prop = StaticMembers()
  static var optProp: Optional = StaticMembers()

  static func method(_: Int) -> StaticMembers { return prop }
  static func method(withLabel: Int) -> StaticMembers { return prop }
  static func optMethod(_: Int) -> StaticMembers? { return optProp }

  static func ==(x: StaticMembers, y: StaticMembers) -> Bool { return true }
}

let staticMembers = StaticMembers()
let optStaticMembers: Optional = StaticMembers()

switch staticMembers {
  case .init: break // expected-error{{member 'init(opt:)' expects argument of type 'Int'}}
  case .init(opt:): break // expected-error{{member 'init(opt:)' expects argument of type 'Int'}}
  case .init(): break

  case .init(0): break
  case .init(_): break // expected-error{{'_' can only appear in a pattern}}
  case .init(let x): break // expected-error{{cannot appear in an expression}}
  case .init(opt: 0): break // expected-error{{value of optional type 'StaticMembers?' must be unwrapped to a value of type 'StaticMembers'}}
  // expected-note@-1 {{force-unwrap using '!' to abort execution if the optional value contains 'nil'}}
  // expected-note@-2 {{coalesce using '??' to provide a default when the optional value contains 'nil'}}

  case .prop: break
  case .optProp: break

  case .method: break // expected-error{{member 'method' expects argument of type 'Int'}}
  case .method(0): break
  case .method(_): break // expected-error{{'_' can only appear in a pattern}}
  case .method(let x): break // expected-error{{cannot appear in an expression}}

  case .method(withLabel:): break // expected-error{{member 'method(withLabel:)' expects argument of type 'Int'}}
  case .method(withLabel: 0): break
  case .method(withLabel: _): break // expected-error{{'_' can only appear in a pattern}}
  case .method(withLabel: let x): break // expected-error{{cannot appear in an expression}}

  case .optMethod: break // expected-error{{member 'optMethod' expects argument of type 'Int'}}
  case .optMethod(0): break
}

_ = 0

// rdar://problem/32241441 - Add fix-it for cases in switch with optional chaining

struct S_32241441 {
  enum E_32241441 {
    case foo
    case bar
  }

  var type: E_32241441 = E_32241441.foo
}

func rdar32241441() {
  let s: S_32241441? = S_32241441()

  switch s?.type { // expected-error {{switch must be exhaustive}} expected-note {{add missing case: '.none'}}
  case .foo: // Ok
    break;
  case .bar: // Ok
    break;
  }
}


// https://github.com/apple/swift/issues/48655

struct One<Two> { // expected-note{{'Two' declared as parameter to type 'One'}}
    public enum E: Error {
        // if you remove associated value, everything works
        case SomeError(String)
    }
}

enum HomeworkError: Error {
case dogAteIt
case forgot
}

func testOne() {
  do {
  } catch let error { // expected-warning{{'catch' block is unreachable because no errors are thrown in 'do' block}}
    if case One.E.SomeError = error {} // expected-error{{generic parameter 'Two' could not be inferred}}
  }
  do {
  } catch HomeworkError.forgot { // expected-warning{{'catch' block is unreachable because no errors are thrown in 'do' block}}
  } catch {
  }
}

// https://github.com/swiftlang/swift/issues/93255
func testOptionalNoneMatchingNil() {
  if case Optional.none = nil {} // expected-error {{generic parameter 'Wrapped' could not be inferred}}
}

// https://github.com/apple/swift/issues/50875
// Constrain initializer expressions of optional some pattern bindings to
// be optional.
func test_50875() -> String {
  struct C {
    subscript (s: String) -> String? {
      return ""
    }
    subscript (s: String) -> [String] {
      return [""]
    }

    func f() -> String? {
      return ""
    }
    func f() -> Int {
      return 3
    }

    func g() -> String {
      return ""
    }

    func h() -> String {
      return ""
    }
    func h() -> Double {
      return 3.0
    }
    func h() -> Int? { //expected-note{{found this candidate}}
      return 2
    }
    func h() -> Float? { //expected-note{{found this candidate}}
      return nil
    }

  }

  let c = C()
  if let s = c[""] {
    return s
  }
  if let s = c.f() {
    return s
  }
  if let s = c.g() { //expected-warning{{initializer for conditional binding has non-optional type 'String'}}
    return s
  }
  if let s = c.h() { //expected-error{{ambiguous use of 'h()'}}
    return s
  }
}

// https://github.com/apple/swift/issues/50338
do {
  enum E {
   case baz
   case bar

      static var member: Self {
          .baz
      }

      static func method() -> Self {
          .bar
      }

      static func methodArg(_: Void) -> Self {
          .baz
      }

      static var none: Self {
          .baz
      }
  }

  let oe: E? = .bar

  switch oe {
   case .bar?: break // Ok
   case .baz: break // Ok
   case .member: break // Ok
   case .missingMember: break // expected-error {{type 'E?' has no member 'missingMember'}}
   case .method(): break // Ok
   case .methodArg(()): break // Ok
   case .none: break // expected-warning {{assuming you mean 'Optional<E>.none'; did you mean 'E.none' instead?}} expected-note {{use 'nil' to silence this warning}} expected-note {{use 'none?' instead}}
   default: break
  }

  let ooe: E?? = .baz

  switch ooe {
   case .bar?: break // Ok
   case .baz: break // Ok
   case .member: break // Ok
   case .missingMember: break // expected-error {{type 'E??' has no member 'missingMember'}}
   case .method(): break // Ok
   case .methodArg(()): break // Ok
   default: break
  }

  if case .baz = ooe {} // Ok
  if case .bar? = ooe {} // Ok
  if case .member = ooe {} // Ok
  if case .missingMember = ooe {} // expected-error {{type 'E??' has no member 'missingMember'}}
  if case .method() = ooe {} // Ok
  if case .methodArg(()) = ooe {} // Ok

  enum M {
    case m
    static func `none`(_: Void) -> Self { .m }
  }

  let om: M? = .m

  switch om {
  case .none: break // Ok
  default: break
  }
}

// rdar://problem/60048356 - `if case` fails when `_` pattern doesn't have a label
func rdar_60048356() {
  typealias Info = (code: ErrorCode, reason: String)

  enum ErrorCode {
    case normalClosure
  }

  enum Failure {
    case closed(Info) // expected-note {{'closed' declared here}}
  }

  enum Reason {
    case close(Failure)
  }

  func test(_ reason: Reason) {
    if case .close(.closed((code: .normalClosure, _))) = reason { // Ok
    }
  }

  // rdar://problem/60061646
  func test(e: Failure) {
    if case .closed(code: .normalClosure, _) = e { // Ok
    // expected-warning@-1 {{enum case 'closed' has one associated value that is a tuple of 2 elements}}
    }
  }

  enum E {
    case foo((x: Int, y: Int)) // expected-note {{declared here}}
    case bar(x: Int, y: Int)   // expected-note {{declared here}}
  }

  func test_destructing(e: E) {
    if case .foo(let x, let y) = e { // Ok (destructring)
    // expected-warning@-1 {{enum case 'foo' has one associated value that is a tuple of 2 elements}}
      _ = x == y
    }
    if case .bar(let tuple) = e { // Ok (matching via tuple)
    // expected-warning@-1 {{enum case 'bar' has 2 associated values; matching them as a tuple is deprecated}}
      _ = tuple.0 == tuple.1
    }
  }
}

// rdar://problem/63510989 - valid pattern doesn't type-check
func rdar63510989() {
  enum Value : P {
    func p() {}
  }

  enum E {
    case single(P?)
    case double(P??)
    case triple(P???)
  }

  func test(e: E) {
    if case .single(_) = e {} // Ok
    if case .single(_ as Value) = e {} // Ok
    if case .single(let v as Value) = e {} // Ok
    // expected-warning@-1 {{immutable value 'v' was never used; consider replacing with '_' or removing it}}
    if case .double(_ as Value) = e {} // Ok
    if case .double(let v as Value) = e {} // Ok
    // expected-warning@-1 {{immutable value 'v' was never used; consider replacing with '_' or removing it}}
    if case .double(let v as Value?) = e {} // Ok
    // expected-warning@-1 {{immutable value 'v' was never used; consider replacing with '_' or removing it}}
    if case .triple(_ as Value) = e {} // Ok
    if case .triple(let v as Value) = e {} // Ok
    // expected-warning@-1 {{immutable value 'v' was never used; consider replacing with '_' or removing it}}
    if case .triple(let v as Value?) = e {} // Ok
    // expected-warning@-1 {{immutable value 'v' was never used; consider replacing with '_' or removing it}}
    if case .triple(let v as Value??) = e {} // Ok
    // expected-warning@-1 {{immutable value 'v' was never used; consider replacing with '_' or removing it}}
  }
}

// rdar://problem/64157451 - compiler crash when using undefined type in pattern
func rdar64157451() {
  enum E {
  case foo(Int)
  }

  func test(e: E) {
    if case .foo(let v as DoeNotExist) = e {} // expected-error {{cannot find type 'DoeNotExist' in scope}}
  }
}

// rdar://80797176 - circular reference incorrectly diagnosed while reaching for a type of a pattern.
func rdar80797176 () {
  for x: Int in [1, 2] where x.bitWidth == 32 { // Ok
  }
}

// https://github.com/apple/swift/issues/60029
for (key, values) in oldName { // expected-error{{cannot find 'oldName' in scope}}
  for (idx, value) in values.enumerated() {
    print(key, idx, value)
  }
}

// https://github.com/apple/swift/issues/60503
func f60503() {
  let (key, _) = settings.enumerate() // expected-error{{cannot find 'settings' in scope}}
  let (_, _) = settings.enumerate() // expected-error{{cannot find 'settings' in scope}}
}

// rdar://105089074
enum EWithIdent<Id> where Id: P {
case test(Id)
}

extension [EWithIdent<Int>] { // expected-error {{type 'Int' does not conform to protocol 'P'}}
  func test() {
    sorted { lhs, rhs in
      switch (rhs, rhs) {
      case let (.test(x), .test(y)): break
        // expected-error@-1 2 {{type 'Element' has no member 'test'}}
      case (_, _): break
      }
    }
  }
}

struct TestIUOMatchOp {
  static func ~= (lhs: TestIUOMatchOp, rhs: TestIUOMatchOp) -> Bool! { nil }
  func foo() {
    if case self = self {}
  }
}

struct TestRecursiveVarRef<T> {
  lazy var e: () -> Int = {e}()
}

func testMultiStmtClosureExprPattern(_ x: Int) {
  if case { (); return x }() = x {}
}

func testExprPatternIsolation() {
  // We type-check ExprPatterns separately, so these are illegal.
  if case 0 = nil {} // expected-error {{'nil' requires a contextual type}}
  let _ = {
    if case 0 = nil {} // expected-error {{'nil' requires a contextual type}}
  }
  for case 0 in nil {} // expected-error {{'nil' requires a contextual type}}
  for case 0 in [nil] {}
  // expected-error@-1 {{type 'Any' cannot conform to 'Equatable'}}
  // expected-note@-2 {{only concrete types such as structs, enums and classes can conform to protocols}}
  // expected-note@-3 {{requirement from conditional conformance of 'Any?' to 'Equatable'}}

  // Though we will try Double for an integer literal...
  let d: Double = 0
  if case d = 0 {}
  let _ = {
    if case d = 0 {}
  }
  for case d in [0] {}

  // But not Float
  let f: Float = 0
  if case f = 0 {} // expected-error {{expression pattern of type 'Float' cannot match values of type 'Int'}}
  let _ = {
    if case f = 0 {} // expected-error {{expression pattern of type 'Float' cannot match values of type 'Int'}}
  }
  for case f in [0] {}  // expected-error {{expression pattern of type 'Float' cannot match values of type 'Int'}}

  enum MultiPayload<T: Equatable>: Equatable {
    case e(T, T)
    static func f(_ x: T, _ y: T) -> Self { .e(x, y) }
  }
  enum E: Equatable {
    case a, b
    static var c: E { .a }
    static var d: E { .b }
  }

  func produceMultiPayload<T>() -> MultiPayload<T> { fatalError() }

  // We type-check ExprPatterns left to right, so only one of these works.
  if case .e(0.0, 0) = produceMultiPayload() {}
  if case .e(0, 0.0) = produceMultiPayload() {} // expected-error {{expression pattern of type 'Double' cannot match values of type 'Int'}}

  for case .e(0.0, 0) in [produceMultiPayload()] {}
  for case .e(0, 0.0) in [produceMultiPayload()] {} // expected-error {{expression pattern of type 'Double' cannot match values of type 'Int'}}

  // Same, because although it's a top-level ExprPattern, we don't resolve
  // that until during solving.
  if case .f(0.0, 0) = produceMultiPayload() {}
  if case .f(0, 0.0) = produceMultiPayload() {} // expected-error {{expression pattern of type 'Double' cannot match values of type 'Int'}}

  if case .e(5, nil) = produceMultiPayload() {} // expected-warning {{type 'Int' is not optional, value can never be nil; this is an error in the Swift 6 language mode}}

  // FIXME: Bad error (https://github.com/apple/swift/issues/64279)
  if case .e(nil, 0) = produceMultiPayload() {}
  // expected-error@-1 {{expression pattern of type 'String' cannot match values of type 'Substring'}}
  // expected-note@-2 {{overloads for '~=' exist with these partially matching parameter lists}}

  if case .e(5, nil) = produceMultiPayload() as MultiPayload<Int?> {}
  if case .e(nil, 0) = produceMultiPayload() as MultiPayload<Int?> {}

  // Enum patterns are solved together.
  if case .e(E.a, .b) = produceMultiPayload() {}
  if case .e(.a, E.b) = produceMultiPayload() {}

  // These also work because they start life as EnumPatterns.
  if case .e(E.c, .d) = produceMultiPayload() {}
  if case .e(.c, E.d) = produceMultiPayload() {}
  for case .e(E.c, .d) in [produceMultiPayload()] {}
  for case .e(.c, E.d) in [produceMultiPayload()] {}

  // Silly, but allowed.
  if case 0: Int? = 0 {} // expected-warning {{non-optional expression of type 'Int' used in a check for optionals}}

  var opt: Int?
  if case opt = 0 {}
}

enum LotsOfOptional {
  case yup(Int?, Int?, Int?, Int?, Int?, Int?, Int?, Int?, Int?, Int?, Int?, Int?, Int?, Int?, Int?)
}
func testLotsOfNil(_ x: LotsOfOptional) {
  if case .yup(nil, nil, nil, nil, nil, nil, nil, nil, nil, nil, nil, nil, nil, nil, nil) = x {}
}

// https://github.com/apple/swift/issues/66752
// FIXME: We ought to improve the diagnostics here
func issue66752(_ x: Result<String, Error>) {
  let _ = {
    if case .failure() = x {}
    // expected-error@-1 {{missing pattern #1 in enum associated value match}}
  }
  let _ = {
    if case (.failure(), let y) = (x, 0) {}
    // expected-error@-1 {{missing pattern #1 in enum associated value match}}
  }
  if case .failure() = x {}
  // expected-error@-1 {{missing pattern #1 in enum associated value match}}
  
  if case (.failure(), let y) = (x, 0) {}
  // expected-error@-1 {{missing pattern #1 in enum associated value match}}
}

// https://github.com/apple/swift/issues/66750
func issue66750(_ x: Result<String, Error>) {
  let _ = {
    switch x {
    case .success:
      "a"
    case .failure():
      // expected-error@-1 {{missing pattern #1 in enum associated value match}}
      "b"
    }
  }
  let _ = {
    switch (x, 0) {
    case (.success, let y):
      "a"
    case (.failure(), let y):
      // expected-error@-1 {{missing pattern #1 in enum associated value match}}
      "b"
    }
  }
  switch x {
  case .success:
    break
  // FIXME: We ought to improve the diagnostics here
  case .failure():
    // expected-error@-1 {{tuple pattern cannot match values of the non-tuple type 'any Error'}}
    break
  }
  switch (x, 0) {
  case (.success, let y):
    break
  // FIXME: We ought to improve the diagnostics here
  case (.failure(), let y):
    // expected-error@-1 {{tuple pattern cannot match values of the non-tuple type 'any Error'}}
    break
  }

  _ = {
    switch x {
    case .success():
      // expected-error@-1 {{missing pattern #1 in enum associated value match}}
      break
    case .failure(let error):
      break
    }
  }
}

// rdar://123466496 - `type of expression is ambiguous without a type annotation` with extra elements
do {
  enum E {
  case test(a: Int, b: String)
  }

  func test(_: (E) -> Void) {
  }

  test {
    switch $0 {
    case .test(a: 42, b: "", c: 0.0): break
      // expected-error@-1 {{tuple pattern has the wrong length for tuple type '(Int, String)'}}
    }
  }
}

func testMatchingNonErrorConformingTypeInClosure(_ x: any Error) {
  enum E {
    case e
  }
  _ = {
    switch x {
    case E.e: // expected-error {{pattern of type 'E' does not conform to expected match type 'Error'}}
      break
    default:
      break
    }
  }
}

// rdar://131819800 - crash in `transformWithPosition` while trying to emit diagnostics for `AllowFunctionTypeMismatch` fix
do {
  enum E {
  case test(kind: Int, defaultsToEmpty: Bool = false)
  }

  func test(e: E) {
    if case .test(kind: _, // expected-error {{tuple pattern has the wrong length for tuple type '(Int, Bool)'}}
                  name: let name?,
                  defaultsToEmpty: _,
                  deprecateName: let deprecatedName?) = e {
    }
  }
}

// Make sure we diagnose 'Undefined' here.
func testUndefinedTypeInPattern(_ x: Int) {
  switch x {
  case Optional<Undefined>.alsoUndefined: // expected-error {{cannot find type 'Undefined' in scope}}
    break
  }
  _ = {
    switch x {
    case Optional<Undefined>.alsoUndefined: // expected-error {{cannot find type 'Undefined' in scope}}
      break
    }
  }
}

// https://github.com/swiftlang/swift/issues/93263
func testPlaceholderAndUnbound() {
  protocol P<T> {
    associatedtype T
  }
  enum E<T>: P { // expected-note 6{{'T' declared as parameter to type 'E'}}
    case x
  }
  func testConcrete(_ e: E<Int>, _ nested: E<E<Int>>) {
    // FIXME: These should all be inferrable.
    switch e {
    case E<_>.x: () // expected-error {{type placeholder not allowed here}}
    case E.x: ()
    }
    switch nested {
    case E<_>.x: () // expected-error {{type placeholder not allowed here}}
    case E.x: ()
    case E<E>.x: () // expected-error {{generic enum type 'E<E>' is ambiguous without explicit generic parameters when matching value of type 'E<E<Int>>'}}
    case E<E<_>>.x: () // expected-error {{type placeholder not allowed here}}
    }

    if case E<_>.x = e {} // expected-error {{type placeholder not allowed here}}
    if case E.x = e {}
    if case E<_>.x = nested {} // expected-error {{type placeholder not allowed here}}
    if case E.x = nested {}
    if case E<E>.x = nested {} // expected-error {{generic enum type 'E<E>' is ambiguous without explicit generic parameters when matching value of type 'E<E<Int>>'}}
    if case E<E<_>>.x = nested {} // expected-error {{type placeholder not allowed here}}

    _ = { switch e { case E<_>.x: () } } // expected-error {{type placeholder not allowed here}}
    _ = { switch e { case E.x: () } }
    _ = { switch nested { case E<_>.x: () } } // expected-error {{type placeholder not allowed here}}
    _ = { switch nested { case E.x: () } }
    _ = { switch nested { case E<E<_>>.x: () } } // expected-error {{type placeholder not allowed here}}
    _ = { switch nested { case E<E>.x: () } } // expected-error {{generic enum type 'E<E>' is ambiguous without explicit generic parameters when matching value of type 'E<E<Int>>'}}
  }

  func testAny(_ any: Any) {
    switch any {
    case E<_>.x: () // expected-error {{type placeholder not allowed here}}
    case E.x: () // expected-error {{generic enum type 'E' is ambiguous without explicit generic parameters when matching value of type 'Any'}}
    case E<E>.x: () // expected-error {{generic enum type 'E<E>' is ambiguous without explicit generic parameters when matching value of type 'Any'}}
    case E<E<_>>.x: () // expected-error {{type placeholder not allowed here}}
    case E<Int>.x: ()
    case E<E<Int>>.x: ()
    default: ()
    }

    if case E<_>.x = any {} // expected-error {{type placeholder not allowed here}}
    if case E.x = any {} // expected-error {{generic parameter 'T' could not be inferred}}
    if case E<E>.x = any {} // expected-error {{generic parameter 'T' could not be inferred}}
    if case E<E<_>>.x = any {} // expected-error {{type placeholder not allowed here}}
    if case E<Int>.x = any {}
    if case E<E<Int>>.x = any {}

    _ = { switch any { case E<_>.x: () } } // expected-error {{type placeholder not allowed here}}
    _ = { switch any { case E.x: () } } // expected-error {{generic parameter 'T' could not be inferred}}
    _ = { switch any { case E<E<_>>.x: () } } // expected-error {{type placeholder not allowed here}}
    _ = { switch any { case E<E>.x: () } } // expected-error {{generic parameter 'T' could not be inferred}}
    _ = { switch any { case E<Int>.x: (); default: () } }
    _ = { switch any { case E<E<Int>>.x: (); default: () } }
  }

  func testParameterizedExistential(_ p: any P<Int>) {
    // FIXME: These should be all inferrable except the E<E<...>> case.
    switch p {
    case E<_>.x: () // expected-error {{type placeholder not allowed here}}
    case E.x: () // expected-error {{generic enum type 'E' is ambiguous without explicit generic parameters when matching value of type 'any P<Int>'}}
    case E<E>.x: () // expected-error {{generic enum type 'E<E>' is ambiguous without explicit generic parameters when matching value of type 'any P<Int>'}}
    case E<E<_>>.x: () // expected-error {{type placeholder not allowed here}}
    case E<Int>.x: ()
    case E<E<Int>>.x: ()
    }

    if case E<_>.x = p {} // expected-error {{type placeholder not allowed here}}
    if case E.x = p {} // expected-error {{generic enum type 'E' is ambiguous without explicit generic parameters when matching value of type 'any P<Int>'}}
    if case E<E>.x = p {} // expected-error {{generic parameter 'T' could not be inferred}}
    if case E<E<_>>.x = p {} // expected-error {{type placeholder not allowed here}}
    if case E<Int>.x = p {}
    if case E<E<Int>>.x = p {} // expected-error {{pattern of type 'E<Int>' cannot match 'Int'}}

    _ = { switch p { case E<_>.x: () } } // expected-error {{type placeholder not allowed here}}
    _ = { switch p { case E.x: () } } // expected-error {{generic enum type 'E' is ambiguous without explicit generic parameters when matching value of type 'any P<Int>'}}
    _ = { switch p { case E<E<_>>.x: () } } // expected-error {{type placeholder not allowed here}}
    _ = { switch p { case E<E>.x: () } } // expected-error {{generic parameter 'T' could not be inferred}} expected-error {{pattern of type 'E<T>' cannot match 'Int'}}
    _ = { switch p { case E<Int>.x: (); default: () } }
    _ = { switch p { case E<E<Int>>.x: (); default: () } } // expected-error {{pattern of type 'E<Int>' cannot match 'Int'}}
  }

  struct Outer<T> {
    // expected-note@-1 4{{'T' declared as parameter to type 'Outer'}}
    // expected-note@-2 {{arguments to generic parameter 'T' ('Int' and 'String') are expected to be equal}}
    // expected-note@-3 3{{arguments to generic parameter 'T' ('String' and 'Int') are expected to be equal}}
    enum Inner { case x }
    enum GenericInner<U> { case x } // expected-note 2{{'U' declared as parameter to type 'Outer.GenericInner'}}
  }

  func testNestedAny(_ a: Any) {
    switch a {
    case Outer.Inner.x: () // expected-error {{generic enum type 'Outer.Inner' is ambiguous without explicit generic parameters when matching value of type 'Any'}}
    case Outer<_>.Inner.x: () // expected-error {{type placeholder not allowed here}}
    case Outer.GenericInner<Int>.x: () // expected-error {{generic enum type 'Outer.GenericInner<Int>' is ambiguous without explicit generic parameters when matching value of type 'Any'}}
    case Outer<Int>.GenericInner.x: () // expected-error {{generic enum type 'Outer<Int>.GenericInner' is ambiguous without explicit generic parameters when matching value of type 'Any'}}
    case Outer<Int>.GenericInner<_>.x: () // expected-error {{type placeholder not allowed here}}
    case Outer<Int>.Inner.x: ()
    case Outer<Int>.GenericInner<Int>.x: ()
    }

    if case Outer.Inner.x = a {} // expected-error {{generic parameter 'T' could not be inferred}}
    if case Outer<_>.Inner.x = a {} // expected-error {{type placeholder not allowed here}}
    if case Outer.GenericInner<Int>.x = a {} // expected-error {{generic parameter 'T' could not be inferred}}
    if case Outer<Int>.GenericInner.x = a {} // expected-error {{generic parameter 'U' could not be inferred}}
    if case Outer<Int>.GenericInner<_>.x = a {} // expected-error {{type placeholder not allowed here}}
    if case Outer<Int>.Inner.x = a {}
    if case Outer<Int>.GenericInner<Int>.x = a {}

    _ = { switch a { case Outer.Inner.x: () } }
    // expected-error@-1 {{generic parameter 'T' could not be inferred}}
    _ = { switch a { case Outer<_>.Inner.x: () } }
    // expected-error@-1 {{type placeholder not allowed here}}
    _ = { switch a { case Outer.GenericInner<Int>.x: () } }
    // expected-error@-1 {{generic parameter 'T' could not be inferred}}
    _ = { switch a { case Outer<Int>.GenericInner.x: () } }
    // expected-error@-1 {{generic parameter 'U' could not be inferred}}
    _ = { switch a { case Outer<Int>.GenericInner<_>.x: () } }
    // expected-error@-1 {{type placeholder not allowed here}}
    _ = { switch a { case Outer<Int>.Inner.x: (); default: () } }
    _ = { switch a { case Outer<Int>.GenericInner<Int>.x: (); default: () } }
  }

  func testNestedConcrete(_ a: Outer<Int>.Inner, _ b: Outer<Int>.GenericInner<String>) {
    // FIXME: The unbound parent case should work here.
    switch a {
    case Outer.Inner.x: () // expected-error {{generic enum type 'Outer.Inner' is ambiguous without explicit generic parameters when matching value of type 'Outer<Int>.Inner'}}
    case Outer<_>.Inner.x: () // expected-error {{type placeholder not allowed here}}
    case Outer<Int>.Inner.x: ()
    case Outer<String>.Inner.x: () // expected-error {{pattern of type 'Outer<String>.Inner' cannot match 'Outer<Int>.Inner'}}
    }

    switch b {
    case Outer<String>.GenericInner.x: () // FIXME: This should be rejected
    case Outer<Int>.GenericInner.x: ()
    case Outer<String>.GenericInner<_>.x: () // expected-error {{type placeholder not allowed here}}
    case Outer.GenericInner.x: ()
    case Outer<_>.GenericInner<_>.x: () // expected-error {{type placeholder not allowed here}}
    case Outer<_>.GenericInner.x: () // expected-error {{type placeholder not allowed here}}
    }

    if case Outer.Inner.x = a {} // expected-error {{generic enum type 'Outer.Inner' is ambiguous without explicit generic parameters when matching value of type 'Outer<Int>.Inner'}}
    if case Outer<_>.Inner.x = a {} // expected-error {{type placeholder not allowed here}}
    if case Outer<Int>.Inner.x = a {}
    if case Outer<String>.Inner.x = a {} // expected-error {{cannot convert parent type 'Outer<Int>' to expected type 'Outer<String>'}}

    if case Outer<String>.GenericInner.x = b {} // expected-error {{cannot convert parent type 'Outer<String>' to expected type 'Outer<Int>'}}
    if case Outer<Int>.GenericInner.x = b {}
    if case Outer<String>.GenericInner<_>.x = b {} // expected-error {{type placeholder not allowed here}}
    if case Outer.GenericInner.x = b {}
    if case Outer<_>.GenericInner<_>.x = b {} // expected-error {{type placeholder not allowed here}}
    if case Outer<_>.GenericInner.x = b {} // expected-error {{type placeholder not allowed here}}

    _ = { switch a { case Outer.Inner.x: () } } // expected-error {{generic enum type 'Outer.Inner' is ambiguous without explicit generic parameters when matching value of type 'Outer<Int>.Inner'}}
    _ = { switch a { case Outer<_>.Inner.x: () } } // expected-error {{type placeholder not allowed here}}
    _ = { switch a { case Outer<Int>.Inner.x: () } }
    _ = { switch a { case Outer<String>.Inner.x: () } } // expected-error {{cannot convert parent type 'Outer<String>' to expected type 'Outer<Int>'}}

    _ = { switch b { case Outer<String>.GenericInner.x: () } } // expected-error {{cannot convert parent type 'Outer<String>' to expected type 'Outer<Int>'}}
    _ = { switch b { case Outer<Int>.GenericInner.x: () } }
    _ = { switch b { case Outer<String>.GenericInner<_>.x: () } } // expected-error {{type placeholder not allowed here}}
    _ = { switch b { case Outer.GenericInner.x: () } }
    _ = { switch b { case Outer<_>.GenericInner<_>.x: () } } // expected-error {{type placeholder not allowed here}}
    _ = { switch b { case Outer<_>.GenericInner.x: () } } // expected-error {{type placeholder not allowed here}}
  }
}

func testGenericAliases() {
  enum E<T> { case x } // expected-note {{arguments to generic parameter 'T'}} expected-note 6{{'T' declared as parameter to type 'E'}}
  struct Outer<T> { // expected-note 4{{'T' declared as parameter to type 'Outer}}
    typealias GenericAlias<U> = E<U> // expected-note 2{{'U' declared as parameter to type 'Outer.GenericAlias'}}
    typealias PassthroughAlias = E
  }
  typealias GenericAlias<T> = E<T> // expected-note 5{{'T' declared as parameter to type 'GenericAlias'}}
  typealias PassthroughAlias = E
  typealias IntE = E<Int>

  func testConcrete(_ e: E<E<Int>>) {
    // FIXME: These should be inferrable
    switch e {
    case E<GenericAlias>.x: () // expected-error {{generic enum type 'E<GenericAlias>' is ambiguous without explicit generic parameters when matching value of type 'E<E<Int>>'}}
    case E<PassthroughAlias>.x: () // expected-error {{generic enum type 'E<E>' is ambiguous without explicit generic parameters when matching value of type 'E<E<Int>>'}}
    case GenericAlias<IntE>.x: ()
    case GenericAlias<E<String>>.x: () // expected-error {{pattern of type 'GenericAlias<E<String>>' (aka 'E<E<String>>') cannot match 'E<E<Int>>'}}
    case PassthroughAlias<IntE>.x: ()
    case PassthroughAlias<PassthroughAlias>.x: () // expected-error {{generic enum type 'E<E>' is ambiguous without explicit generic parameters when matching value of type 'E<E<Int>>'}}
    case PassthroughAlias<GenericAlias>.x: () // expected-error {{generic enum type 'E<GenericAlias>' is ambiguous without explicit generic parameters when matching value of type 'E<E<Int>>'}}
    case GenericAlias<PassthroughAlias>.x: () // expected-error {{generic enum type 'GenericAlias<E>' (aka 'E<E>') is ambiguous without explicit generic parameters when matching value of type 'E<E<Int>>'}}
    case GenericAlias<GenericAlias>.x: () // expected-error {{generic enum type 'GenericAlias<GenericAlias>' (aka 'E<GenericAlias>') is ambiguous without explicit generic parameters when matching value of type 'E<E<Int>>'}}
    case Outer<Int>.GenericAlias<IntE>.x: ()
    case Outer<GenericAlias>.PassthroughAlias<IntE>.x: ()
    case Outer<PassthroughAlias>.GenericAlias<IntE>.x: ()

    case Outer<_>.GenericAlias<_>.x: () // expected-error {{type placeholder not allowed here}}
    case Outer<_>.PassthroughAlias<_>.x: () // expected-error {{type placeholder not allowed here}}
    case Outer.GenericAlias<_>.x: () // expected-error {{type placeholder not allowed here}}
    case Outer.PassthroughAlias<_>.x: () // expected-error {{type placeholder not allowed here}}

    case Outer.GenericAlias.x: () // expected-error {{generic parameter 'T' could not be inferred}} expected-note {{explicitly specify}}
    case Outer.PassthroughAlias.x: ()

    case Outer.GenericAlias<IntE>.x: ()
    case Outer.PassthroughAlias<IntE>.x: ()
    case Outer.PassthroughAlias<PassthroughAlias>.x: () // expected-error {{generic enum type 'E<E>' is ambiguous without explicit generic parameters when matching value of type 'E<E<Int>>'}}
    case Outer.PassthroughAlias<GenericAlias>.x: () // expected-error {{generic enum type 'E<GenericAlias>' is ambiguous without explicit generic parameters when matching value of type 'E<E<Int>>'}}
    case Outer.GenericAlias<PassthroughAlias>.x: () // expected-error {{generic enum type 'E<E>' is ambiguous without explicit generic parameters when matching value of type 'E<E<Int>>'}}
    case Outer.GenericAlias<GenericAlias>.x: () // expected-error {{generic enum type 'E<GenericAlias>' is ambiguous without explicit generic parameters when matching value of type 'E<E<Int>>'}}
    }

    if case E<GenericAlias>.x = e {} // expected-error {{generic enum type 'E<GenericAlias>' is ambiguous without explicit generic parameters when matching value of type 'E<E<Int>>'}}
    if case E<PassthroughAlias>.x = e {} // expected-error {{generic enum type 'E<E>' is ambiguous without explicit generic parameters when matching value of type 'E<E<Int>>'}}
    if case GenericAlias<IntE>.x = e {}
    if case GenericAlias<E<String>>.x = e {} // expected-error {{cannot assign value of type 'E<E<Int>>' to type 'GenericAlias<E<String>>' (aka 'E<E<String>>')}}
    if case PassthroughAlias<IntE>.x = e {}
    if case PassthroughAlias<PassthroughAlias>.x = e {} // expected-error {{generic enum type 'E<E>' is ambiguous without explicit generic parameters when matching value of type 'E<E<Int>>'}}
    if case PassthroughAlias<GenericAlias>.x = e {} // expected-error {{generic enum type 'E<GenericAlias>' is ambiguous without explicit generic parameters when matching value of type 'E<E<Int>>'}}
    if case GenericAlias<PassthroughAlias>.x = e {} // expected-error {{generic enum type 'GenericAlias<E>' (aka 'E<E>') is ambiguous without explicit generic parameters when matching value of type 'E<E<Int>>'}}
    if case GenericAlias<GenericAlias>.x = e {} // expected-error {{generic enum type 'GenericAlias<GenericAlias>' (aka 'E<GenericAlias>') is ambiguous without explicit generic parameters when matching value of type 'E<E<Int>>'}}
    if case Outer<Int>.GenericAlias<IntE>.x = e {}
    if case Outer<GenericAlias>.PassthroughAlias<IntE>.x = e {}
    if case Outer<PassthroughAlias>.GenericAlias<IntE>.x = e {}

    if case Outer<_>.GenericAlias<_>.x = e {} // expected-error {{type placeholder not allowed here}}
    if case Outer<_>.PassthroughAlias<_>.x = e {} // expected-error {{type placeholder not allowed here}}
    if case Outer.GenericAlias<_>.x = e {} // expected-error {{type placeholder not allowed here}}
    if case Outer.PassthroughAlias<_>.x = e {} // expected-error {{type placeholder not allowed here}}

    if case Outer.GenericAlias.x = e {} // expected-error {{generic parameter 'T' could not be inferred}} expected-note {{explicitly specify}}
    if case Outer.PassthroughAlias.x = e {}

    if case Outer.GenericAlias<IntE>.x = e {}
    if case Outer.PassthroughAlias<IntE>.x = e {}
    if case Outer.PassthroughAlias<PassthroughAlias>.x = e {} // expected-error {{generic enum type 'E<E>' is ambiguous without explicit generic parameters when matching value of type 'E<E<Int>>'}}
    if case Outer.PassthroughAlias<GenericAlias>.x = e {} // expected-error {{generic enum type 'E<GenericAlias>' is ambiguous without explicit generic parameters when matching value of type 'E<E<Int>>'}}
    if case Outer.GenericAlias<PassthroughAlias>.x = e {} // expected-error {{generic enum type 'E<E>' is ambiguous without explicit generic parameters when matching value of type 'E<E<Int>>'}}
    if case Outer.GenericAlias<GenericAlias>.x = e {} // expected-error {{generic enum type 'E<GenericAlias>' is ambiguous without explicit generic parameters when matching value of type 'E<E<Int>>'}}
  }

  func testAny(_ a: Any) {
    switch a {
    case E<GenericAlias>.x: () // expected-error {{generic enum type 'E<GenericAlias>' is ambiguous without explicit generic parameters when matching value of type 'Any'}}
    case E<PassthroughAlias>.x: () // expected-error {{generic enum type 'E<E>' is ambiguous without explicit generic parameters when matching value of type 'Any'}}
    case GenericAlias<IntE>.x: ()
    case GenericAlias<E<String>>.x: ()
    case PassthroughAlias<IntE>.x: ()
    case PassthroughAlias<PassthroughAlias>.x: () // expected-error {{generic enum type 'E<E>' is ambiguous without explicit generic parameters when matching value of type 'Any'}}
    case PassthroughAlias<GenericAlias>.x: () // expected-error {{generic enum type 'E<GenericAlias>' is ambiguous without explicit generic parameters when matching value of type 'Any'}}
    case GenericAlias<PassthroughAlias>.x: () // expected-error {{generic enum type 'GenericAlias<E>' (aka 'E<E>') is ambiguous without explicit generic parameters when matching value of type 'Any'}}
    case GenericAlias<GenericAlias>.x: () // expected-error {{generic enum type 'GenericAlias<GenericAlias>' (aka 'E<GenericAlias>') is ambiguous without explicit generic parameters when matching value of type 'Any'}}
    case Outer<Int>.GenericAlias<IntE>.x: ()
    case Outer<GenericAlias>.PassthroughAlias<IntE>.x: ()
    case Outer<PassthroughAlias>.GenericAlias<IntE>.x: ()

    case Outer<_>.GenericAlias<_>.x: () // expected-error {{type placeholder not allowed here}}
    case Outer<_>.PassthroughAlias<_>.x: () // expected-error {{type placeholder not allowed here}}
    case Outer.GenericAlias<_>.x: () // expected-error {{type placeholder not allowed here}}
    case Outer.PassthroughAlias<_>.x: () // expected-error {{type placeholder not allowed here}}

    case Outer.GenericAlias.x: ()
      // expected-error@-1 {{generic parameter 'T' could not be inferred}} expected-note@-1 {{explicitly specify}}
      // expected-error@-2 {{generic parameter 'U' could not be inferred}} expected-note@-2 {{explicitly specify}}
      // expected-error@-3 {{expression pattern of type 'E<U>' cannot match values of type 'Any'}}
    case Outer.PassthroughAlias.x: ()
      // expected-error@-1 {{generic enum type 'E' is ambiguous without explicit generic parameters when matching value of type 'Any'}}

    case Outer.GenericAlias<IntE>.x: ()
    case Outer.PassthroughAlias<IntE>.x: ()
    case Outer.PassthroughAlias<PassthroughAlias>.x: () // expected-error {{generic enum type 'E<E>' is ambiguous without explicit generic parameters when matching value of type 'Any'}}
    case Outer.PassthroughAlias<GenericAlias>.x: () // expected-error {{generic enum type 'E<GenericAlias>' is ambiguous without explicit generic parameters when matching value of type 'Any'}}
    case Outer.GenericAlias<PassthroughAlias>.x: () // expected-error {{generic enum type 'E<E>' is ambiguous without explicit generic parameters when matching value of type 'Any'}}
    case Outer.GenericAlias<GenericAlias>.x: () // expected-error {{generic enum type 'E<GenericAlias>' is ambiguous without explicit generic parameters when matching value of type 'Any'}}
    }

    if case E<GenericAlias>.x = a {} // expected-error {{generic parameter 'T' could not be inferred}}
    if case E<PassthroughAlias>.x = a {} // expected-error {{generic parameter 'T' could not be inferred}}
    if case GenericAlias<IntE>.x = a {}
    if case GenericAlias<E<String>>.x = a {}
    if case PassthroughAlias<IntE>.x = a {}
    if case PassthroughAlias<PassthroughAlias>.x = a {} // expected-error {{generic parameter 'T' could not be inferred}}
    if case PassthroughAlias<GenericAlias>.x = a {} // expected-error {{generic parameter 'T' could not be inferred}}
    if case GenericAlias<PassthroughAlias>.x = a {} // expected-error {{generic parameter 'T' could not be inferred}}
    if case GenericAlias<GenericAlias>.x = a {} // expected-error {{generic parameter 'T' could not be inferred}}
    if case Outer<Int>.GenericAlias<IntE>.x = a {}
    if case Outer<GenericAlias>.PassthroughAlias<IntE>.x = a {}
    if case Outer<PassthroughAlias>.GenericAlias<IntE>.x = a {}

    if case Outer<_>.GenericAlias<_>.x = a {} // expected-error {{type placeholder not allowed here}}
    if case Outer<_>.PassthroughAlias<_>.x = a {} // expected-error {{type placeholder not allowed here}}
    if case Outer.GenericAlias<_>.x = a {} // expected-error {{type placeholder not allowed here}}
    if case Outer.PassthroughAlias<_>.x = a {} // expected-error {{type placeholder not allowed here}}

    if case Outer.GenericAlias.x = a {}
    // expected-error@-1 {{generic parameter 'T' could not be inferred}} expected-note@-1 {{explicitly specify}}
    // expected-error@-2 {{generic parameter 'U' could not be inferred}} expected-note@-2 {{explicitly specify}}
    // expected-error@-3 {{expression pattern of type 'E<U>' cannot match values of type 'Any'}}
    if case Outer.PassthroughAlias.x = a {}
    // expected-error@-1 {{generic parameter 'T' could not be inferred}}

    if case Outer.GenericAlias<IntE>.x = a {}
    if case Outer.PassthroughAlias<IntE>.x = a {}
    if case Outer.PassthroughAlias<PassthroughAlias>.x = a {} // expected-error {{generic parameter 'T' could not be inferred}}
    if case Outer.PassthroughAlias<GenericAlias>.x = a {} // expected-error {{generic parameter 'T' could not be inferred}}
    if case Outer.GenericAlias<PassthroughAlias>.x = a {} // expected-error {{generic parameter 'T' could not be inferred}}
    if case Outer.GenericAlias<GenericAlias>.x = a {} // expected-error {{generic parameter 'T' could not be inferred}}
  }
}

func testDeprecated() {
  enum E<T> { case x }

  @available(*, deprecated)
  enum Deprecated { case x, y(Int) }

  enum Outer {
    @available(*, deprecated)
    enum Inner { case x }
  }

  // expected-warning@+2 {{'Deprecated' is deprecated}}
  // expected-warning@+1 {{'Inner' is deprecated}}
  func foo(_ a: Deprecated, _ b: Outer.Inner) {
    // Make sure we only emit these warnings once.
    switch a {
    case Deprecated.x: () // expected-warning {{'Deprecated' is deprecated}}
    case Deprecated.y(let i): _ = i // expected-warning {{'Deprecated' is deprecated}}
    }
    switch b {
    case Outer.Inner.x: () // expected-warning {{'Inner' is deprecated}}
    }
    if case Deprecated.x = a {} // expected-warning {{'Deprecated' is deprecated}}
    if case Deprecated.y(let i) = a { _ = i } // expected-warning {{'Deprecated' is deprecated}}
    if case Outer.Inner.x = b {} // expected-warning {{'Inner' is deprecated}}
    _ = {
      switch a {
      case Deprecated.x: return 0 // expected-warning {{'Deprecated' is deprecated}}
      case Deprecated.y(let i): return i // expected-warning {{'Deprecated' is deprecated}}
      }
      switch b {
      case Outer.Inner.x: () // expected-warning {{'Inner' is deprecated}}
      }
    }
  }
}

func testPatternConformances() {
  enum E<T> { case x }

  enum WithHashable<T: Hashable> { case x }
  struct NotHashable {}
  protocol Q {}

  // FIXME: These diagnostics should only be emitted once.
  func foo(_ any: Any) {
    switch any {
    case WithHashable<NotHashable>.x: () // expected-error 2 {{type 'NotHashable' does not conform to protocol 'Hashable'}}
    case E<UnsafePointer<Void>>.x: () // expected-warning 2 {{UnsafePointer<Void> has been replaced by UnsafeRawPointer}}
    case E<any (any Q)>.x: () // expected-error 2 {{redundant 'any' in type 'any any Q'}}
    case E<(a: Int)>.x: () // expected-error 2 {{cannot create a single-element tuple with an element label}}
    case E<(a: Int, a: Int)>.x: () // expected-error 2 {{cannot create a tuple with a duplicate element label}}
    }

    if case WithHashable<NotHashable>.x = any {} // expected-error 2 {{type 'NotHashable' does not conform to protocol 'Hashable'}}
    if case E<UnsafePointer<Void>>.x = any {} // expected-warning 2 {{UnsafePointer<Void> has been replaced by UnsafeRawPointer}}
    if case E<any (any Q)>.x = any {} // expected-error 2 {{redundant 'any' in type 'any any Q'}}
    if case E<(a: Int)>.x = any {} // expected-error 2 {{cannot create a single-element tuple with an element label}}
    if case E<(a: Int, a: Int)>.x = any {} // expected-error 2 {{cannot create a tuple with a duplicate element label}}

    _ = { switch any { case WithHashable<NotHashable>.x: () } }
    // expected-error@-1 2 {{type 'NotHashable' does not conform to protocol 'Hashable'}}
    _ = { switch any { case E<UnsafePointer<Void>>.x: (); default: () } }
    // expected-warning@-1 2 {{UnsafePointer<Void> has been replaced by UnsafeRawPointer}}
    _ = { switch any { case E<any (any Q)>.x: (); default: () } }
    // expected-error@-1 2 {{redundant 'any' in type 'any any Q'}}
    _ = { switch any { case E<(a: Int)>.x: (); default: () } }
    // expected-error@-1 2 {{cannot create a single-element tuple with an element label}}
    _ = { switch any { case E<(a: Int, a: Int)>.x: (); default: () } }
    // expected-error@-1 2 {{cannot create a tuple with a duplicate element label}}
  }
}

enum SelfPattern<T> {
  case x
  func foo() {
    // FIXME: We should only emit a single diagnostic here.
    switch self {
    case Self<Int>.x: break
      // expected-error@-1 2{{cannot specialize 'Self'}}
      // expected-note@-2 2{{did you mean to explicitly reference 'SelfPattern' instead?}}
    default: break
    }
  }
}

func testUndefinedInClosureVar() {
  // Make sure we don't produce "failed to produce diagnostic"
  _ = {
    var x: Undefined // expected-error {{cannot find type 'Undefined' in scope}}
  }
  _ = {
    for x: Undefined in [0] {} // expected-error {{cannot find type 'Undefined' in scope}}
  }
}

// Test 'guard let' with non-Optional bindings.
do {
  protocol P {}

  class Base {}

  class First: Base, P {}
  class Second: Base, P {}

  func invalidGuardLetInitializer(b: Bool, c1: First, c2: First?, c3: [First], d: Second) {
    guard let _: First = c1 else { return }
    // expected-warning@-1 {{initializer for conditional binding has non-optional type 'First'}}

    guard let _: P = c1 else { return }
    // expected-warning@-1 {{initializer for conditional binding has non-optional type 'any P'}}

    guard let _: P = b ? c1 : c1 else { return }
    // expected-warning@-1 {{initializer for conditional binding has non-optional type 'any P'}}

    guard let _: P = c2 != nil ? c2! : c1 else { return }
    // expected-warning@-1 {{initializer for conditional binding has non-optional type 'any P'}}

    guard let _: P = c3.first != nil ? c3.first! : c1 else { return }
    // expected-warning@-1 {{initializer for conditional binding has non-optional type 'any P'}}

    guard let _: P = b ? c1 : d else { return }
    // expected-warning@-1 {{initializer for conditional binding has non-optional type 'any P'}}

    guard let _: P = c2 != nil ? c2! : d else { return }
    // expected-warning@-1 {{initializer for conditional binding has non-optional type 'any P'}}

    guard let _: P = c3.first != nil ? c3.first! : d else { return }
    // expected-warning@-1 {{initializer for conditional binding has non-optional type 'any P'}}
  }
}

func testMissingPatternDiagnosticsInExpressionContext() {
  enum Kind {
    case test(_: Int, _: String, _: Int, x: String)
  }

  func test(k: Kind) {
    if case .test() = k {} // expected-error {{missing patterns #1, #2, #3, #4 in enum associated value match}} {{19-19=<#Int#>, <#String#>, <#Int#>, <#String#>}}
    if case let .test(_, answer, _) = k {} // expected-error {{missing pattern #4 in enum associated value match}} {{35-35=, <#String#>}}
    if case let .test(_, answer) = k {} // expected-error {{missing patterns #3, #4 in enum associated value match}} {{32-32=, <#Int#>, <#String#>}}
  }
}

// https://github.com/swiftlang/swift/issues/82520
func testNestedMissingMembers() {
  enum E {
    case e
  }

  func foo(_ e: E) {
    if case .a(.x) = e { // expected-error {{type 'E' has no member 'a'}}
    }
  }
}

// https://github.com/swiftlang/swift/issues/56302
// Matching an optional against a non-optional 'as'/'is' pattern implicitly
// unwraps it, so the test is not always true.
func testAsPatternImplicitOptionalUnwrap(maybeInt: Int?, int: Int, doubleOpt: Int??) {
  if case let x as Int = maybeInt { _ = x } // no warning
  if case is Int = maybeInt {} // no warning
  switch maybeInt {
  case let x as Int: _ = x // no warning
  default: break
  }

  if case let x as Int = int { _ = x } // expected-warning {{'as' test is always true}} expected-warning {{'if' condition is always true}}
  if case is Int = int {} // expected-warning {{'is' test is always true}} expected-warning {{'if' condition is always true}}
  if case let x as Int? = maybeInt { _ = x } // expected-warning {{'as' test is always true}} expected-warning {{'if' condition is always true}}

  if case let x as Int? = doubleOpt { _ = x } // no warning
  if case let x as Int = doubleOpt { _ = x } // no warning
  if case let x as Int?? = doubleOpt { _ = x } // expected-warning {{'as' test is always true}} expected-warning {{'if' condition is always true}}
}

// Pack expansions aren't supported in tuple patterns. A parenthesized pack
// expansion is a single-element, unlabeled tuple expression, which previously
// crashed when resolved to a tuple pattern.
func testPackExpansionInTuplePattern<each T>(_ t: repeat each T, x: Int, y: Int?, z: (Int, Int), l: (a: Int, b: Int)) {
  switch x {
  case (repeat each t): break // expected-error {{value pack expansion is not supported in a tuple pattern}}
  default: break
  }

  if case (repeat each t)? = y {} // expected-error {{value pack expansion is not supported in a tuple pattern}}
  if case .some((repeat each t)) = y {} // expected-error {{value pack expansion is not supported in a tuple pattern}}

  switch (repeat each t) {
  case (repeat each t): break // expected-error {{value pack expansion is not supported in a tuple pattern}}
  default: break
  }

  switch (repeat each t, 0) {
  case (repeat each t, 0): break // expected-error {{value pack expansion is not supported in a tuple pattern}}
  default: break
  }

  switch z {
  case (repeat each t, let w): _ = w // expected-error {{value pack expansion is not supported in a tuple pattern}}
  default: break
  }

  switch l {
  case (a: repeat each t, b: 0): break // expected-error {{value pack expansion is not supported in a tuple pattern}}
  default: break
  }
}
