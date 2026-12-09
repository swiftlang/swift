// Whether a declaration is invalid must not leak into, or be reset by, the
// declarations nested inside it.

// RUN: %target-typecheck-verify-swift -enable-experimental-feature Lifetimes \
// RUN:   -enable-experimental-feature ParserASTGen
// RUN: %target-typecheck-verify-swift -enable-experimental-feature Lifetimes

// REQUIRES: swift_swift_parser
// REQUIRES: swift_feature_ParserASTGen
// REQUIRES: swift_feature_Lifetimes
// UNSUPPORTED: parser_astgen
// This test compares ASTGen with the C++ parser, so forcing ASTGen on everywhere
// would make the second RUN line a second ASTGen run.

struct S {
  // The accessors of 'x' are invalid, even after the nested binding 'y'.
  var x { // expected-error {{computed property must have an explicit type}}
    // expected-error@-1 {{type annotation missing in pattern}}
    set {
      var y: Int { 0 }
      _ = y
    }
  }
}

struct NE: ~Escapable {
  // A rejected attribute makes an initializer invalid, as it does a function.
  @_lifetime() // expected-error {{expected 'copy', 'borrow', or '&' followed by an identifier or 'self' in lifetime dependence specifier}}
  init(x: borrowing Int) {}
}

// Generating the function 'g' in a default argument does not make 'f' valid
// again. (The C++ parser reports 'f' after any default argument.)
@_lifetime() // expected-error {{expected 'copy', 'borrow', or '&' followed by an identifier or 'self' in lifetime dependence specifier}}
func f(
  x: borrowing Int,
  y: Int = { func g() {}; return 0 }()
) -> NE { fatalError() } // expected-cparser-error {{a function with a non-'Escapable' result requires '@_lifetime(...)'}}

