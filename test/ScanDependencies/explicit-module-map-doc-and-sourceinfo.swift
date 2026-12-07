// RUN: %empty-directory(%t)
// RUN: %empty-directory(%t/inputs)
// RUN: %empty-directory(%t/sg)
// RUN: split-file %s %t

// Build SwiftShims.pcm for explicit compilation.
// RUN: %target-swift-emit-pcm -module-name SwiftShims %swift-lib-dir/swift/shims/module.modulemap -o %t/inputs/SwiftShims.pcm

// Build module B with doc comments, .swiftdoc, and .swiftsourceinfo.
// RUN: %target-swift-frontend -emit-module -enable-library-evolution \
// RUN:   -emit-module-path %t/inputs/B.swiftmodule \
// RUN:   -emit-module-doc-path %t/inputs/B.swiftdoc \
// RUN:   -emit-module-source-info-path %t/inputs/B.swiftsourceinfo \
// RUN:   -module-cache-path %t/module-cache %t/B.swift -module-name B \
// RUN:   -disable-implicit-string-processing-module-import -disable-implicit-concurrency-module-import

// Build explicit module maps (valid docPath/sourceInfoPath and missing docPath).
// RUN: %{python} %t/make_maps.py %t/inputs %stdlib_module %ononesupport_module %swift-lib-dir/swift/shims/module.modulemap

// 1. With valid map: comments AND source location from .swiftsourceinfo are loaded.
// RUN: %target-swift-ide-test -print-module-comments -module-to-print=B -enable-swiftsourceinfo \
// RUN:   -source-filename %t/A.swift -explicit-swift-module-map-file %t/inputs/map_valid.json \
// RUN:   | %FileCheck %s --check-prefix=WITH-SOURCEINFO

// 2. With missing docPath: loader must not crash and still loads B.
// RUN: %target-swift-ide-test -print-module-comments -module-to-print=B \
// RUN:   -source-filename %t/A.swift -explicit-swift-module-map-file %t/inputs/map_missing_doc.json \
// RUN:   | %FileCheck %s --check-prefix=MISSING-DOC

// 3. Symbol graph emission with explicit module map preserves doc comments AND source locations
//    from @_exported import B.
// RUN: %target-swift-frontend -emit-module %t/A.swift -module-name A \
// RUN:   -emit-module-path %t/A.swiftmodule \
// RUN:   -disable-implicit-swift-modules \
// RUN:   -explicit-swift-module-map-file %t/inputs/map_valid.json \
// RUN:   -disable-implicit-string-processing-module-import -disable-implicit-concurrency-module-import \
// RUN:   -emit-symbol-graph -emit-symbol-graph-dir %t/sg
// RUN: %FileCheck %s --check-prefix=SYMGRAPH < %t/sg/A.symbols.json

// 4. With -ignore-module-source-info: doc comments from .swiftdoc are preserved,
//    while source location from B.swiftsourceinfo is omitted.
// RUN: %empty-directory(%t/sg_no_si)
// RUN: %target-swift-frontend -emit-module %t/A.swift -module-name A \
// RUN:   -emit-module-path %t/A_no_si.swiftmodule \
// RUN:   -disable-implicit-swift-modules \
// RUN:   -ignore-module-source-info \
// RUN:   -explicit-swift-module-map-file %t/inputs/map_valid.json \
// RUN:   -disable-implicit-string-processing-module-import -disable-implicit-concurrency-module-import \
// RUN:   -emit-symbol-graph -emit-symbol-graph-dir %t/sg_no_si
// RUN: %FileCheck %s --check-prefix=SYMGRAPH-NO-SI --implicit-check-not=B.swift < %t/sg_no_si/A.symbols.json

// WITH-SOURCEINFO: B.swift:2:15: Struct/BThing RawComment=[/// Doc comment on BThing.
// MISSING-DOC: Struct/BThing RawComment=none

// SYMGRAPH-DAG: "text":"Doc comment on AThing."
// SYMGRAPH-DAG: "text":"Doc comment on BThing."
// SYMGRAPH-DAG: "uri":"file://{{.*}}B.swift"

// SYMGRAPH-NO-SI-DAG: "text":"Doc comment on AThing."
// SYMGRAPH-NO-SI-DAG: "text":"Doc comment on BThing."

//--- B.swift
/// Doc comment on BThing.
public struct BThing {
  /// Doc comment on BThing.value.
  public var value: Int
  public init(value: Int) { self.value = value }
}

//--- A.swift
@_exported public import B

/// Doc comment on AThing.
public struct AThing {
  public init() {}
}

//--- make_maps.py
import json, os, sys

input_dir, stdlib, onone, shims_map = sys.argv[1:5]
common = [
    {"moduleName": "Swift", "modulePath": stdlib, "isFramework": False},
    {"moduleName": "SwiftOnoneSupport", "modulePath": onone, "isFramework": False},
    {
        "moduleName": "SwiftShims",
        "isFramework": False,
        "clangModuleMapPath": shims_map,
        "clangModulePath": os.path.join(input_dir, "SwiftShims.pcm"),
    },
]
valid = [
    {
        "moduleName": "B",
        "modulePath": os.path.join(input_dir, "B.swiftmodule"),
        "docPath": os.path.join(input_dir, "B.swiftdoc"),
        "sourceInfoPath": os.path.join(input_dir, "B.swiftsourceinfo"),
        "isFramework": False,
    },
] + common
missing_doc = [
    {
        "moduleName": "B",
        "modulePath": os.path.join(input_dir, "B.swiftmodule"),
        "docPath": os.path.join(input_dir, "DoesNotExist.swiftdoc"),
        "isFramework": False,
    },
] + common
with open(os.path.join(input_dir, "map_valid.json"), "w") as f:
    json.dump(valid, f, indent=2)
with open(os.path.join(input_dir, "map_missing_doc.json"), "w") as f:
    json.dump(missing_doc, f, indent=2)
