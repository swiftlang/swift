// The dependency scanner serializes its diagnostics to SARIF.

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// The dependency scanner sets up its own diagnostic consumer.
// RUN: %swift-scan-test -action scan_dependency -- %target-swift-frontend -parse-stdlib %t/test.swift \
// RUN:   -serialize-diagnostics-sarif-path %t/scan.sarif
// RUN: %sarif-diff %S/Inputs/expected-sarif/sarif-diagnostics-dependency-scan.sarif < %t/scan.sarif

// A scan run directly by the frontend writes the same log.
// RUN: not %target-swift-frontend -scan-dependencies -parse-stdlib %t/test.swift \
// RUN:   -serialize-diagnostics-sarif-path %t/standalone.sarif
// RUN: %sarif-diff %S/Inputs/expected-sarif/sarif-diagnostics-dependency-scan.sarif < %t/standalone.sarif

// REQUIRES: swift_sarif

//--- test.swift
import DoesNotExist
