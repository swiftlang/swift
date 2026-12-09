// In the module graph, an `@objc` member must have a `dynamicLookup` node, as
// it has in the graph of its file, whether `@objc` is written or inferred, here
// from `@objcMembers` on a superclass. A client that calls the member through
// `AnyObject` depends on that node, so without it, no change to the member
// reaches the client.
// REQUIRES: objc_interop
// XFAIL: *

// DEFINE: %{args} = -emit-module -module-name A -parse-as-library \
// DEFINE:   -experimental-skip-non-inlinable-function-bodies-without-types

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// RUN: %target-swift-frontend -typecheck -module-name A -primary-file %t/C.swift \
// RUN:   -emit-reference-dependencies-path %t/C.swiftdeps
// RUN: %target-swift-frontend %{args} -o %t/written.swiftmodule %t/C.swift
// RUN: %swift-dependency-tool --to-yaml --input-filename=%t/C.swiftdeps --output-filename=%t/written-file.yaml
// RUN: %swift-dependency-tool --to-yaml --input-filename=%t/written.swiftmodule --output-filename=%t/written-module.yaml
// RUN: %FileCheck %s -DNAME=fetchValue < %t/written-file.yaml
// RUN: %FileCheck %s -DNAME=fetchValue < %t/written-module.yaml

// RUN: %target-swift-frontend -typecheck -module-name A %t/Base.swift -primary-file %t/Sub.swift \
// RUN:   -emit-reference-dependencies-path %t/Sub.swiftdeps
// RUN: %target-swift-frontend %{args} -o %t/inferred.swiftmodule %t/Base.swift %t/Sub.swift
// RUN: %swift-dependency-tool --to-yaml --input-filename=%t/Sub.swiftdeps --output-filename=%t/inferred-file.yaml
// RUN: %swift-dependency-tool --to-yaml --input-filename=%t/inferred.swiftmodule --output-filename=%t/inferred-module.yaml
// RUN: %FileCheck %s -DNAME=refresh < %t/inferred-file.yaml
// RUN: %FileCheck %s -DNAME=refresh < %t/inferred-module.yaml

// CHECK:      kind: dynamicLookup
// CHECK-NEXT: aspect: interface
// CHECK-NEXT: context: ''
// CHECK-NEXT: name: [[NAME]]{{$}}

//--- C.swift
import Foundation
public class C: NSObject { @objc public func fetchValue() {} }

//--- Base.swift
import Foundation
@objcMembers open class Base: NSObject {}

//--- Sub.swift
open class Sub: Base { public func refresh() {} }
