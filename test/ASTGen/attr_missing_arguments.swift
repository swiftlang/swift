// RUN: %target-typecheck-verify-swift -parse-as-library -enable-experimental-feature ParserASTGen

// REQUIRES: swift_swift_parser
// REQUIRES: swift_feature_ParserASTGen

// An argument list that has no argument at all, for attributes that need a
// string literal.
@_cdecl() func cdecl1() {} // expected-error {{expected string literal in '_cdecl' attribute}}
@_silgen_name() func silgen1() {} // expected-error {{expected string literal in '_silgen_name' attribute}}
@_semantics() func semantics1() {} // expected-error {{expected string literal in '_semantics' attribute}}
@_section() var section1 = 0 // expected-error {{expected string literal in '_section' attribute}}
// expected-warning@-1 {{'@_section' has been renamed to '@section'}}

// A wrongly-typed argument names the attribute.
@_cdecl(1) func cdecl2() {} // expected-error {{expected string literal in '_cdecl' attribute}}
@_semantics(x) func semantics2() {} // expected-error {{expected string literal in '_semantics' attribute}}

// A platform with no annotations.
@available(macOS) func available1() {} // expected-error {{expected ',' in 'available' attribute}}
// expected-warning@-1 {{expected 'introduced', 'deprecated', or 'obsoleted' in '@available' attribute for macOS}}

// Attributes whose option is an arbitrary identifier, diagnosed as the C++
// parser's parseSingleAttrOptionIdentifier does.
@_objcRuntimeName() class RuntimeName1 {} // expected-error {{expected '_objcRuntimeName' option to be an identifier}}
@_objcRuntimeName(1) class RuntimeName2 {} // expected-error {{expected '_objcRuntimeName' option to be an identifier}}
@_objcRuntimeName(a.b) class RuntimeName3 {} // expected-error {{expected ')' in '_objcRuntimeName' attribute}}
@_objcRuntimeName(a, b) class RuntimeName4 {} // expected-error {{expected ')' in '_objcRuntimeName' attribute}}
@_swift_native_objc_runtime_base() class RuntimeBase1 {} // expected-error {{expected '_swift_native_objc_runtime_base' option to be an identifier}}
@_projectedValueProperty() struct Projected1 {} // expected-error {{expected '_projectedValueProperty' option to be an identifier}}
@_projectedValueProperty struct Projected2 {} // expected-error {{expected '(' in '_projectedValueProperty' attribute}}
@implementation(1) extension Int {} // expected-error {{expected 'implementation' option to be an identifier}}
