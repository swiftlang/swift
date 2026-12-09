// {"kind":"typecheck","signature":"$s11swiftASTGen26CompilerBuildConfigurationV9canImport10importPath7versionSbSay01_C11SwiftSyntax05TokenL0V_SStG_01_cK8IfConfig03CanG7VersionOtKFSbSo16BridgedStringRefVXEfU0_","signatureAssert":"Assertion failed: (size() >= 1 && \"must have a top-level module\"), function Module","signatureNext":"$s11swiftASTGen26CompilerBuildConfigurationV9canImport10importPath7versionSbSay01_C11SwiftSyntax05TokenL0V_SStG_01_cK8IfConfig03CanG7VersionOtKFSbSo16BridgedStringRefVXEfU0_TA"}
// RUN: not --crash %target-swift-frontend -typecheck %s
// REQUIRES: swift_swift_parser
#if canImport(#available
