// REQUIRES: swift_swift_parser

// RUN: %empty-directory(%t)
// RUN: %host-build-swift -swift-version 5 -emit-library -o %t/%target-library-name(MacroDefinition) -module-name=MacroDefinition %S/Inputs/syntax_macro_definitions.swift -g -no-toolchain-stdlib-rpath

// RUN: %target-swift-frontend -swift-version 5 -typecheck -diagnostic-style=llvm -load-plugin-library %t/%target-library-name(MacroDefinition) %s -module-name MacroUser 2> %t/diags.txt
// RUN: %FileCheck %s --check-prefix=DIAG < %t/diags.txt
// RUN: %FileCheck %s --check-prefix=DIAG-NEG < %t/diags.txt

// RUN: %target-swift-frontend -swift-version 5 -typecheck -diagnostic-style=swift -load-plugin-library %t/%target-library-name(MacroDefinition) %s -module-name MacroUser 2> %t/diags-swift.txt
// RUN: %FileCheck %s --check-prefix=DIAG < %t/diags-swift.txt
// RUN: %FileCheck %s --check-prefix=DIAG-NEG < %t/diags-swift.txt

// RUN: %if swift_feature_ParserASTGen %{ %target-swift-frontend -swift-version 5 -typecheck -diagnostic-style=llvm -load-plugin-library %t/%target-library-name(MacroDefinition) %s -module-name MacroUser -enable-experimental-feature ParserASTGen 2> %t/diags-astgen.txt %}
// RUN: %if swift_feature_ParserASTGen %{ %FileCheck %s --check-prefix=DIAG < %t/diags-astgen.txt %}
// RUN: %if swift_feature_ParserASTGen %{ %FileCheck %s --check-prefix=DIAG-NEG < %t/diags-astgen.txt %}

// RUN: %target-swift-frontend -swift-version 5 -emit-ir -g -load-plugin-library %t/%target-library-name(MacroDefinition) %s -module-name MacroUser -o %t/out.ll
// RUN: %FileCheck %s --check-prefix=IR < %t/out.ll
// RUN: %FileCheck %s --check-prefix=IR-NEG < %t/out.ll

// A #sourceLocation in a macro expansion that names the expansion's own file
// by its #fileID ("MacroUser/macro_sourcelocation_fileid.swift") refers to
// this file, not to a file of that name relative to the working directory.
// DIAG-NEG-NOT: {{^}}MacroUser/macro_sourcelocation_fileid.swift
// IR-NEG-NOT: !DIFile(filename: "MacroUser/macro_sourcelocation_fileid.swift"

@freestanding(expression)
macro sourceLocationDirective(_ file: String = "") -> Void =
  #externalMacro(module: "MacroDefinition", type: "SourceLocationDirectiveMacro")

// IR-DAG: ![[MAIN:[0-9]+]] = !DIFile(filename: "{{.*}}{{/|\\\\}}Macros{{/|\\\\}}macro_sourcelocation_fileid.swift",

public func useFileID() {
  // DIAG-DAG: {{.*[/\\]}}Macros{{[/\\]}}macro_sourcelocation_fileid.swift:[[# @LINE + 2]]:{{[0-9]+}}: warning: initialization of immutable value 'unused' was never used
  // IR-DAG: !DILexicalBlock(scope: !{{[0-9]+}}, file: ![[MAIN]], line: [[# @LINE + 1]], column: {{[0-9]+}})
  #sourceLocationDirective
}

// A file the #fileID mapping does not apply to keeps its name, but does not
// get the expansion's text as its source.
public func useOtherFile() {
  // DIAG-DAG: {{^}}elsewhere.swift:[[# @LINE + 2]]:{{[0-9]+}}: warning: initialization of immutable value 'unused' was never used
  // IR-DAG: !DIFile(filename: "elsewhere.swift", directory: "{{[^"]*}}"){{$}}
  #sourceLocationDirective("elsewhere.swift")
}
