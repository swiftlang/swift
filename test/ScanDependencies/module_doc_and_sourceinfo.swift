// RUN: %empty-directory(%t)
// RUN: %empty-directory(%t/module-cache)
// RUN: %empty-directory(%t/prebuilt-cache/TextualMod.swiftmodule)
// RUN: %empty-directory(%t/mods)
// RUN: %empty-directory(%t/explicit)
// RUN: %empty-directory(%t/mods/BinaryProject.swiftmodule/Project)
// RUN: %empty-directory(%t/mods/TextualMod.swiftmodule/Project)
// RUN: %empty-directory(%t/mods/PrivateTextual.swiftmodule)
// RUN: split-file %s %t

// 1. Flat binary module with adjacent .swiftdoc and .swiftsourceinfo.
// RUN: %target-swift-frontend -emit-module %t/BinaryAdjacent.swift -module-name BinaryAdjacent \
// RUN:   -emit-module-path %t/mods/BinaryAdjacent.swiftmodule \
// RUN:   -emit-module-doc-path %t/mods/BinaryAdjacent.swiftdoc \
// RUN:   -emit-module-source-info-path %t/mods/BinaryAdjacent.swiftsourceinfo \
// RUN:   -disable-implicit-string-processing-module-import -disable-implicit-concurrency-module-import

// 2. Bundle binary module with .swiftdoc and BOTH adjacent + Project/ .swiftsourceinfo
//    (Project/ must win, matching implicit loading precedence).
// RUN: %target-swift-frontend -emit-module %t/BinaryProject.swift -module-name BinaryProject \
// RUN:   -emit-module-path %t/mods/BinaryProject.swiftmodule/%target-swiftmodule-name \
// RUN:   -emit-module-doc-path %t/mods/BinaryProject.swiftmodule/%target-swiftdoc-name \
// RUN:   -emit-module-source-info-path %t/mods/BinaryProject.swiftmodule/Project/%target-swiftsourceinfo-name \
// RUN:   -disable-implicit-string-processing-module-import -disable-implicit-concurrency-module-import
// RUN: cp %t/mods/BinaryProject.swiftmodule/Project/%target-swiftsourceinfo-name \
// RUN:   %t/mods/BinaryProject.swiftmodule/%target-swiftsourceinfo-name

// 3. Explicit binary module passed via -swift-module-file= (not in -I),
//    plus a non-.swiftmodule path (must NOT attach sibling NonStdExt.swiftdoc).
// RUN: %target-swift-frontend -emit-module %t/ExplicitBin.swift -module-name ExplicitBin \
// RUN:   -emit-module-path %t/explicit/ExplicitBin.swiftmodule \
// RUN:   -emit-module-doc-path %t/explicit/ExplicitBin.swiftdoc \
// RUN:   -emit-module-source-info-path %t/explicit/ExplicitBin.swiftsourceinfo \
// RUN:   -disable-implicit-string-processing-module-import -disable-implicit-concurrency-module-import
// RUN: %target-swift-frontend -emit-module %t/NonStdExt.swift -module-name NonStdExt \
// RUN:   -emit-module-path %t/explicit/NonStdExt.v2 \
// RUN:   -emit-module-doc-path %t/explicit/NonStdExt.swiftdoc \
// RUN:   -disable-implicit-string-processing-module-import -disable-implicit-concurrency-module-import

// 4. Textual .swiftinterface module with .swiftdoc and Project/ .swiftsourceinfo.
// RUN: %target-swift-frontend -emit-module %t/TextualMod.swift -module-name TextualMod \
// RUN:   -enable-library-evolution \
// RUN:   -emit-module-path %t/mods/TextualMod.swiftmodule/%target-swiftmodule-name \
// RUN:   -emit-module-interface-path %t/mods/TextualMod.swiftmodule/%target-swiftinterface-name \
// RUN:   -emit-module-doc-path %t/mods/TextualMod.swiftmodule/%target-swiftdoc-name \
// RUN:   -emit-module-source-info-path %t/mods/TextualMod.swiftmodule/Project/%target-swiftsourceinfo-name \
// RUN:   -disable-implicit-string-processing-module-import -disable-implicit-concurrency-module-import
// RUN: rm %t/mods/TextualMod.swiftmodule/%target-swiftmodule-name

// 5. Textual module with .private.swiftinterface + .swiftdoc (doc has base triple name, not .private.).
// RUN: %target-swift-frontend -emit-module %t/PrivateTextual.swift -module-name PrivateTextual \
// RUN:   -enable-library-evolution \
// RUN:   -emit-module-path %t/mods/PrivateTextual.swiftmodule/%target-swiftmodule-name \
// RUN:   -emit-module-interface-path %t/mods/PrivateTextual.swiftmodule/%target-swiftinterface-name \
// RUN:   -emit-private-module-interface-path %t/mods/PrivateTextual.swiftmodule/%target-private-swiftinterface-name \
// RUN:   -emit-module-doc-path %t/mods/PrivateTextual.swiftmodule/%target-swiftdoc-name \
// RUN:   -disable-implicit-string-processing-module-import -disable-implicit-concurrency-module-import
// RUN: rm %t/mods/PrivateTextual.swiftmodule/%target-swiftmodule-name

// Scan directly with swift-frontend and serialize the scan cache.
// RUN: %target-swift-frontend -scan-dependencies %t/Client.swift -module-name Client \
// RUN:   -I %t/mods -swift-module-file=ExplicitBin=%t/explicit/ExplicitBin.swiftmodule \
// RUN:   -swift-module-file=NonStdExt=%t/explicit/NonStdExt.v2 \
// RUN:   -serialize-dependency-scan-cache -dependency-scan-cache-path %t/scan.moddepcache \
// RUN:   -module-cache-path %t/module-cache -o %t/deps.json \
// RUN:   -disable-implicit-string-processing-module-import -disable-implicit-concurrency-module-import
// RUN: %validate-json %t/deps.json > %t/deps.formatted.json
// RUN: %FileCheck %s --check-prefix=BIN-ADJACENT < %t/deps.formatted.json
// RUN: %FileCheck %s --check-prefix=BIN-PROJECT < %t/deps.formatted.json
// RUN: %FileCheck %s --check-prefix=EXPLICIT-BIN < %t/deps.formatted.json
// RUN: %FileCheck %s --check-prefix=NON-STD-EXT < %t/deps.formatted.json
// RUN: %FileCheck %s --check-prefix=TEXTUAL < %t/deps.formatted.json
// RUN: %FileCheck %s --check-prefix=PRIVATE-TEXTUAL < %t/deps.formatted.json

// Verify round-trip cache serialization preserves all moduleDocPath / moduleSourceInfoPath fields.
// RUN: %target-swift-frontend -scan-dependencies \
// RUN:   -load-dependency-scan-cache -validate-prior-dependency-scan-cache \
// RUN:   -dependency-scan-cache-path %t/scan.moddepcache \
// RUN:   %t/Client.swift -module-name Client \
// RUN:   -I %t/mods -swift-module-file=ExplicitBin=%t/explicit/ExplicitBin.swiftmodule \
// RUN:   -swift-module-file=NonStdExt=%t/explicit/NonStdExt.v2 \
// RUN:   -module-cache-path %t/module-cache -o %t/deps_roundtrip.json \
// RUN:   -disable-implicit-string-processing-module-import -disable-implicit-concurrency-module-import
// RUN: %validate-json %t/deps_roundtrip.json > %t/deps_roundtrip.formatted.json
// RUN: %FileCheck %s --check-prefix=BIN-ADJACENT < %t/deps_roundtrip.formatted.json
// RUN: %FileCheck %s --check-prefix=BIN-PROJECT < %t/deps_roundtrip.formatted.json
// RUN: %FileCheck %s --check-prefix=EXPLICIT-BIN < %t/deps_roundtrip.formatted.json
// RUN: %FileCheck %s --check-prefix=NON-STD-EXT < %t/deps_roundtrip.formatted.json
// RUN: %FileCheck %s --check-prefix=TEXTUAL < %t/deps_roundtrip.formatted.json
// RUN: %FileCheck %s --check-prefix=PRIVATE-TEXTUAL < %t/deps_roundtrip.formatted.json

// Verify libSwiftScan C API path emits the same JSON.
// RUN: %swift-scan-test -action scan_dependency -- %target-swift-frontend -emit-module \
// RUN:   %t/Client.swift -module-name Client -resource-dir %swift-lib-dir/swift \
// RUN:   -I %t/mods -swift-module-file=ExplicitBin=%t/explicit/ExplicitBin.swiftmodule \
// RUN:   -swift-module-file=NonStdExt=%t/explicit/NonStdExt.v2 \
// RUN:   -module-cache-path %t/module-cache \
// RUN:   -disable-implicit-string-processing-module-import -disable-implicit-concurrency-module-import \
// RUN:   > %t/deps_libswiftscan.json
// RUN: %validate-json %t/deps_libswiftscan.json > %t/deps_libswiftscan.formatted.json
// RUN: %FileCheck %s --check-prefix=BIN-ADJACENT < %t/deps_libswiftscan.formatted.json
// RUN: %FileCheck %s --check-prefix=BIN-PROJECT < %t/deps_libswiftscan.formatted.json
// RUN: %FileCheck %s --check-prefix=EXPLICIT-BIN < %t/deps_libswiftscan.formatted.json
// RUN: %FileCheck %s --check-prefix=NON-STD-EXT < %t/deps_libswiftscan.formatted.json
// RUN: %FileCheck %s --check-prefix=TEXTUAL < %t/deps_libswiftscan.formatted.json
// RUN: %FileCheck %s --check-prefix=PRIVATE-TEXTUAL < %t/deps_libswiftscan.formatted.json

// 6. Prebuilt module cache candidate promoted to binary: the compiled module lives
//    in prebuilt-cache (with no .swiftdoc/.swiftsourceinfo there), while the scanner
//    must still report the .swiftdoc and Project/ .swiftsourceinfo next to the interface.
// RUN: %target-swift-frontend -compile-module-from-interface \
// RUN:   -o %t/prebuilt-cache/TextualMod.swiftmodule/%target-swiftmodule-name \
// RUN:   -module-name TextualMod -disable-interface-lock \
// RUN:   -disable-implicit-string-processing-module-import -disable-implicit-concurrency-module-import \
// RUN:   %t/mods/TextualMod.swiftmodule/%target-swiftinterface-name
// RUN: %target-swift-frontend -scan-dependencies -scanner-module-validation \
// RUN:   %t/Client.swift -module-name Client \
// RUN:   -I %t/mods -swift-module-file=ExplicitBin=%t/explicit/ExplicitBin.swiftmodule \
// RUN:   -swift-module-file=NonStdExt=%t/explicit/NonStdExt.v2 \
// RUN:   -sdk %t -prebuilt-module-cache-path %t/prebuilt-cache \
// RUN:   -module-cache-path %t/module-cache -o %t/deps_prebuilt.json \
// RUN:   -disable-implicit-string-processing-module-import -disable-implicit-concurrency-module-import
// RUN: %validate-json %t/deps_prebuilt.json > %t/deps_prebuilt.formatted.json
// RUN: %FileCheck %s --check-prefix=PREBUILT-PROMOTED < %t/deps_prebuilt.formatted.json

// BIN-ADJACENT:      "compiledModulePath": "{{.*}}mods{{[/\\]+}}BinaryAdjacent.swiftmodule",
// BIN-ADJACENT:      "moduleDocPath": "{{.*}}mods{{[/\\]+}}BinaryAdjacent.swiftdoc",
// BIN-ADJACENT-NEXT: "moduleSourceInfoPath": "{{.*}}mods{{[/\\]+}}BinaryAdjacent.swiftsourceinfo",

// BIN-PROJECT:      "compiledModulePath": "{{.*}}mods{{[/\\]+}}BinaryProject.swiftmodule{{[/\\]+}}{{.*}}{{swiftmodule}}",
// BIN-PROJECT:      "moduleDocPath": "{{.*}}mods{{[/\\]+}}BinaryProject.swiftmodule{{[/\\]+}}{{.*}}{{swiftdoc}}",
// BIN-PROJECT-NEXT: "moduleSourceInfoPath": "{{.*}}mods{{[/\\]+}}BinaryProject.swiftmodule{{[/\\]+}}Project{{[/\\]+}}{{.*}}{{swiftsourceinfo}}",

// EXPLICIT-BIN:      "compiledModulePath": "{{.*}}explicit{{[/\\]+}}ExplicitBin.swiftmodule",
// EXPLICIT-BIN:      "moduleDocPath": "{{.*}}explicit{{[/\\]+}}ExplicitBin.swiftdoc",
// EXPLICIT-BIN-NEXT: "moduleSourceInfoPath": "{{.*}}explicit{{[/\\]+}}ExplicitBin.swiftsourceinfo",

// NON-STD-EXT:      "compiledModulePath": "{{.*}}explicit{{[/\\]+}}NonStdExt.v2",
// NON-STD-EXT:      "userModuleVersion":
// NON-STD-EXT-NEXT: "isFramework": false

// PRIVATE-TEXTUAL:      "moduleInterfacePath": "{{.*}}mods{{[/\\]+}}PrivateTextual.swiftmodule{{[/\\]+}}{{.*}}{{private.swiftinterface}}",
// PRIVATE-TEXTUAL:      "userModuleVersion":
// PRIVATE-TEXTUAL-NEXT: "moduleDocPath": "{{.*}}mods{{[/\\]+}}PrivateTextual.swiftmodule{{[/\\]+}}{{.*}}{{swiftdoc}}",
// PRIVATE-TEXTUAL-NEXT: "isFramework": false

// TEXTUAL:      "moduleInterfacePath": "{{.*}}mods{{[/\\]+}}TextualMod.swiftmodule{{[/\\]+}}{{.*}}{{swiftinterface}}",
// TEXTUAL:      "userModuleVersion":
// TEXTUAL-NEXT: "moduleDocPath": "{{.*}}mods{{[/\\]+}}TextualMod.swiftmodule{{[/\\]+}}{{.*}}{{swiftdoc}}",
// TEXTUAL-NEXT: "moduleSourceInfoPath": "{{.*}}mods{{[/\\]+}}TextualMod.swiftmodule{{[/\\]+}}Project{{[/\\]+}}{{.*}}{{swiftsourceinfo}}",

// PREBUILT-PROMOTED:      "compiledModulePath": "{{.*}}prebuilt-cache{{[/\\]+}}TextualMod.swiftmodule{{[/\\]+}}{{.*}}{{swiftmodule}}",
// PREBUILT-PROMOTED:      "moduleDocPath": "{{.*}}mods{{[/\\]+}}TextualMod.swiftmodule{{[/\\]+}}{{.*}}{{swiftdoc}}",
// PREBUILT-PROMOTED-NEXT: "moduleSourceInfoPath": "{{.*}}mods{{[/\\]+}}TextualMod.swiftmodule{{[/\\]+}}Project{{[/\\]+}}{{.*}}{{swiftsourceinfo}}",

//--- BinaryAdjacent.swift
/// Doc for binaryAdjacentFunc.
public func binaryAdjacentFunc() {}

//--- BinaryProject.swift
/// Doc for binaryProjectFunc.
public func binaryProjectFunc() {}

//--- ExplicitBin.swift
/// Doc for explicitBinFunc.
public func explicitBinFunc() {}

//--- NonStdExt.swift
/// Doc for nonStdExtFunc.
public func nonStdExtFunc() {}

//--- TextualMod.swift
/// Doc for textualModFunc.
public func textualModFunc() {}

//--- PrivateTextual.swift
/// Doc for privateTextualFunc.
public func privateTextualFunc() {}

//--- Client.swift
import BinaryAdjacent
import BinaryProject
import ExplicitBin
import NonStdExt
import TextualMod
import PrivateTextual
