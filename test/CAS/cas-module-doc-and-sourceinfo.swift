// RUN: %empty-directory(%t)
// RUN: mkdir -p %t/cas %t/bin-mods %t/text-mods/Project %t/sg %t/sg-no-si
// RUN: split-file %s %t

// 1. Build a binary module with adjacent .swiftdoc and .swiftsourceinfo.
// RUN: %target-swift-frontend -emit-module -module-name BinaryDep \
// RUN:   -emit-module-path %t/bin-mods/BinaryDep.swiftmodule \
// RUN:   -emit-module-doc-path %t/bin-mods/BinaryDep.swiftdoc \
// RUN:   -emit-module-source-info-path %t/bin-mods/BinaryDep.swiftsourceinfo \
// RUN:   -enable-library-evolution -swift-version 5 \
// RUN:   -disable-implicit-string-processing-module-import -disable-implicit-concurrency-module-import -parse-stdlib \
// RUN:   %t/BinaryDep.swift

// 2. Build a textual .swiftinterface module with .swiftdoc and Project/ .swiftsourceinfo.
// RUN: %target-swift-frontend -emit-module -module-name TextualDep \
// RUN:   -emit-module-path %t/text-mods/TextualDep.swiftmodule \
// RUN:   -emit-module-interface-path %t/text-mods/TextualDep.swiftinterface \
// RUN:   -emit-module-doc-path %t/text-mods/TextualDep.swiftdoc \
// RUN:   -emit-module-source-info-path %t/text-mods/Project/TextualDep.swiftsourceinfo \
// RUN:   -enable-library-evolution -swift-version 5 \
// RUN:   -disable-implicit-string-processing-module-import -disable-implicit-concurrency-module-import -parse-stdlib \
// RUN:   %t/TextualDep.swift
// RUN: rm %t/text-mods/TextualDep.swiftmodule

// 3. Scan dependencies with CAS enabled: verify moduleDocCacheKey and moduleSourceInfoCacheKey
//    are emitted for both binary and textual modules (direct, real serialized scan cache
//    reload + validation, incremental missing-sidecar CAS invalidation, and libSwiftScan).
// RUN: %target-swift-frontend -scan-dependencies -module-name Client \
// RUN:   -module-cache-path %t/clang-module-cache \
// RUN:   -I %t/bin-mods -I %t/text-mods \
// RUN:   -swift-version 5 -cache-compile-job -cas-path %t/cas \
// RUN:   -serialize-dependency-scan-cache -dependency-scan-cache-path %t/scan.moddepcache \
// RUN:   -disable-implicit-string-processing-module-import -disable-implicit-concurrency-module-import -parse-stdlib \
// RUN:   %t/Client.swift -o %t/deps.json
// RUN: %validate-json %t/deps.json > %t/deps.formatted.json
// RUN: %FileCheck %s --check-prefix=SCAN-BIN < %t/deps.formatted.json
// RUN: %FileCheck %s --check-prefix=SCAN-TEXT < %t/deps.formatted.json

// 3a. Reload and validate the serialized scan cache (all CAS inputs present -> no invalidation).
// RUN: %target-swift-frontend -scan-dependencies -module-name Client \
// RUN:   -module-cache-path %t/clang-module-cache \
// RUN:   -I %t/bin-mods -I %t/text-mods \
// RUN:   -swift-version 5 -cache-compile-job -cas-path %t/cas \
// RUN:   -Rdependency-scan-cache -load-dependency-scan-cache -validate-prior-dependency-scan-cache \
// RUN:   -dependency-scan-cache-path %t/scan.moddepcache \
// RUN:   -disable-implicit-string-processing-module-import -disable-implicit-concurrency-module-import -parse-stdlib \
// RUN:   %t/Client.swift -o %t/deps-cached.json 2>&1 \
// RUN:   | %FileCheck %s --check-prefix=CACHE-REUSE --implicit-check-not="invalidated"
// RUN: %validate-json %t/deps-cached.json > %t/deps-cached.formatted.json
// RUN: %FileCheck %s --check-prefix=SCAN-BIN < %t/deps-cached.formatted.json
// RUN: %FileCheck %s --check-prefix=SCAN-TEXT < %t/deps-cached.formatted.json
// CACHE-REUSE: Incremental module scan: Re-using serialized module scanning dependency cache from:

// 3b. Incremental validation invalidates when moduleDocCacheKey or moduleSourceInfoCacheKey
//     is missing from CAS (asserting the exact missing sidecar CASID in each remark).
// RUN: llvm-cas make-blob --cas %t/cas-missing-si --data %t/bin-mods/BinaryDep.swiftdoc > %t/bin-doc.casid
// RUN: llvm-cas make-blob --cas %t/cas-tmp-si --data %t/bin-mods/BinaryDep.swiftsourceinfo > %t/bin-si.casid
// RUN: %target-swift-frontend -scan-dependencies -module-name Client \
// RUN:   -module-cache-path %t/clang-module-cache \
// RUN:   -I %t/bin-mods -I %t/text-mods \
// RUN:   -swift-version 5 -cache-compile-job -cas-path %t/cas-empty \
// RUN:   -Rdependency-scan-cache -load-dependency-scan-cache -validate-prior-dependency-scan-cache \
// RUN:   -dependency-scan-cache-path %t/scan.moddepcache \
// RUN:   -disable-implicit-string-processing-module-import -disable-implicit-concurrency-module-import -parse-stdlib \
// RUN:   %t/Client.swift -o %t/deps-empty-cas.json 2> %t/empty-cas.remarks
// RUN: %{python} %t/helpers.py check-missing-cas %t/bin-doc.casid %t/empty-cas.remarks

// RUN: %target-swift-frontend -scan-dependencies -module-name Client \
// RUN:   -module-cache-path %t/clang-module-cache \
// RUN:   -I %t/bin-mods -I %t/text-mods \
// RUN:   -swift-version 5 -cache-compile-job -cas-path %t/cas-missing-si \
// RUN:   -Rdependency-scan-cache -load-dependency-scan-cache -validate-prior-dependency-scan-cache \
// RUN:   -dependency-scan-cache-path %t/scan.moddepcache \
// RUN:   -disable-implicit-string-processing-module-import -disable-implicit-concurrency-module-import -parse-stdlib \
// RUN:   %t/Client.swift -o %t/deps-missing-si.json 2> %t/missing-si.remarks
// RUN: %{python} %t/helpers.py check-missing-cas %t/bin-si.casid %t/missing-si.remarks

// RUN: %swift-scan-test -action scan_dependency -cas-path %t/cas -- \
// RUN:   %target-swift-frontend -scan-dependencies -module-name Client \
// RUN:   -module-cache-path %t/clang-module-cache \
// RUN:   -I %t/bin-mods -I %t/text-mods \
// RUN:   -swift-version 5 -cache-compile-job -cas-path %t/cas \
// RUN:   -disable-implicit-string-processing-module-import -disable-implicit-concurrency-module-import -parse-stdlib \
// RUN:   %t/Client.swift > %t/deps-libswiftscan.json
// RUN: %validate-json %t/deps-libswiftscan.json > %t/deps-libswiftscan.formatted.json
// RUN: %FileCheck %s --check-prefix=SCAN-BIN < %t/deps-libswiftscan.formatted.json
// RUN: %FileCheck %s --check-prefix=SCAN-TEXT < %t/deps-libswiftscan.formatted.json

// SCAN-BIN: "swiftPrebuiltExternal": "BinaryDep"
// SCAN-BIN: "compiledModulePath": "{{.*}}BinaryDep.swiftmodule"
// SCAN-BIN: "moduleDocPath": "{{.*}}BinaryDep.swiftdoc"
// SCAN-BIN: "moduleSourceInfoPath": "{{.*}}BinaryDep.swiftsourceinfo"
// SCAN-BIN: "moduleCacheKey": "llvmcas://
// SCAN-BIN: "moduleDocCacheKey": "llvmcas://
// SCAN-BIN: "moduleSourceInfoCacheKey": "llvmcas://

// SCAN-TEXT: "swift": "TextualDep"
// SCAN-TEXT: "moduleInterfacePath": "{{.*}}TextualDep.swiftinterface"
// SCAN-TEXT: "moduleCacheKey": "llvmcas://
// SCAN-TEXT: "moduleDocPath": "{{.*}}TextualDep.swiftdoc"
// SCAN-TEXT: "moduleSourceInfoPath": "{{.*}}Project{{[/\\]+}}TextualDep.swiftsourceinfo"
// SCAN-TEXT: "moduleDocCacheKey": "llvmcas://
// SCAN-TEXT: "moduleSourceInfoCacheKey": "llvmcas://

// 4. Compile TextualDep into CAS so its moduleCacheKey is populated in ActionCache.
// RUN: %{python} %S/Inputs/BuildCommandExtractor.py %t/deps.json TextualDep > %t/TextualDep.cmd
// RUN: %swift_frontend_plain @%t/TextualDep.cmd -Rcache-compile-job 2>&1 | %FileCheck %s --check-prefix=CACHE-MISS

// 5. Build explicit module map including sidecar CASIDs and store it in CAS.
// RUN: %{python} %S/Inputs/GenerateExplicitModuleMap.py --include-sidecars %t/deps.json > %t/map.json
// RUN: llvm-cas make-blob --cas %t/cas --data %t/map.json > %t/map.casid
// RUN: %{python} %S/Inputs/BuildCommandExtractor.py %t/deps.json Client > %t/Client.cmd

// 6. Emit symbol graph via cached compilation (cache miss -> cache hit):
//    both doc comments and source locations from BinaryDep and TextualDep must appear.
// RUN: %target-swift-frontend-plain -emit-module -emit-module-path %t/Client.swiftmodule \
// RUN:   -emit-symbol-graph -emit-symbol-graph-dir %t/sg \
// RUN:   -module-name Client -swift-version 5 -cache-compile-job -cas-path %t/cas \
// RUN:   -disable-implicit-swift-modules \
// RUN:   -disable-implicit-string-processing-module-import -disable-implicit-concurrency-module-import -parse-stdlib \
// RUN:   -explicit-swift-module-map-file @%t/map.casid \
// RUN:   %t/Client.swift @%t/Client.cmd -Rcache-compile-job 2>&1 | %FileCheck %s --check-prefix=CACHE-MISS
// RUN: %FileCheck %s --check-prefix=SYMGRAPH < %t/sg/Client.symbols.json

// RUN: rm -rf %t/sg && mkdir -p %t/sg
// RUN: %target-swift-frontend-plain -emit-module -emit-module-path %t/Client.swiftmodule \
// RUN:   -emit-symbol-graph -emit-symbol-graph-dir %t/sg \
// RUN:   -module-name Client -swift-version 5 -cache-compile-job -cas-path %t/cas \
// RUN:   -disable-implicit-swift-modules \
// RUN:   -disable-implicit-string-processing-module-import -disable-implicit-concurrency-module-import -parse-stdlib \
// RUN:   -explicit-swift-module-map-file @%t/map.casid \
// RUN:   %t/Client.swift @%t/Client.cmd -Rcache-compile-job 2>&1 | %FileCheck %s --check-prefix=CACHE-HIT
// RUN: %FileCheck %s --check-prefix=SYMGRAPH < %t/sg/Client.symbols.json

// SYMGRAPH-DAG: Doc comment on ClientThing.
// SYMGRAPH-DAG: Doc comment on BinaryThing.
// SYMGRAPH-DAG: Doc comment on TextualThing.

// 7. Verify ExplicitCASModuleLoader loads moduleSourceInfoCacheKey (and respects
//    -ignore-module-source-info): a malformed .swiftsourceinfo CAS blob triggers a
//    diagnostic naming sourceInfoPath, and -ignore-module-source-info suppresses it.
// RUN: llvm-cas make-blob --cas %t/cas --data %t/bad.swiftsourceinfo > %t/bad-si.casid
// RUN: %{python} %t/helpers.py patch-map %t/map.json %t/bad-si.casid moduleSourceInfoCacheKey > %t/map-bad-si.json
// RUN: llvm-cas make-blob --cas %t/cas --data %t/map-bad-si.json > %t/map-bad-si.casid

// RUN: %target-swift-frontend-plain -emit-module -emit-module-path %t/ClientBadSI.swiftmodule \
// RUN:   -emit-symbol-graph -emit-symbol-graph-dir %t/sg-no-si \
// RUN:   -module-name Client -swift-version 5 -cache-compile-job -cas-path %t/cas \
// RUN:   -disable-implicit-swift-modules \
// RUN:   -disable-implicit-string-processing-module-import -disable-implicit-concurrency-module-import -parse-stdlib \
// RUN:   -explicit-swift-module-map-file @%t/map-bad-si.casid \
// RUN:   %t/Client.swift @%t/Client.cmd 2>&1 | %FileCheck %s --check-prefix=BAD-SI
// BAD-SI: warning: '{{.*}}BinaryDep.swiftsourceinfo' is either malformed or generated by a different Swift version

// RUN: %target-swift-frontend-plain -emit-module -emit-module-path %t/ClientIgnoreSI.swiftmodule \
// RUN:   -emit-symbol-graph -emit-symbol-graph-dir %t/sg-no-si \
// RUN:   -ignore-module-source-info \
// RUN:   -module-name Client -swift-version 5 -cache-compile-job -cas-path %t/cas \
// RUN:   -disable-implicit-swift-modules \
// RUN:   -disable-implicit-string-processing-module-import -disable-implicit-concurrency-module-import -parse-stdlib \
// RUN:   -explicit-swift-module-map-file @%t/map-bad-si.casid \
// RUN:   %t/Client.swift @%t/Client.cmd 2>&1 | %FileCheck %s --check-prefix=IGNORE-SI --allow-empty
// IGNORE-SI-NOT: malformed
// RUN: %FileCheck %s --check-prefix=SYMGRAPH < %t/sg-no-si/Client.symbols.json

// 8. Missing sidecar CAS object must diagnose an error and fail compilation rather than
//    silently succeeding (and poisoning the compile job action cache).
// RUN: llvm-cas make-blob --cas %t/cas-other --data %t/absent.blob > %t/absent.casid
// RUN: %{python} %t/helpers.py patch-map %t/map.json %t/absent.casid moduleDocCacheKey > %t/map-missing-doc.json
// RUN: llvm-cas make-blob --cas %t/cas --data %t/map-missing-doc.json > %t/map-missing-doc.casid
// RUN: not %target-swift-frontend-plain -emit-module -emit-module-path %t/ClientMissingDoc.swiftmodule \
// RUN:   -module-name Client -swift-version 5 -cache-compile-job -cas-path %t/cas \
// RUN:   -disable-implicit-swift-modules \
// RUN:   -disable-implicit-string-processing-module-import -disable-implicit-concurrency-module-import -parse-stdlib \
// RUN:   -explicit-swift-module-map-file @%t/map-missing-doc.casid \
// RUN:   %t/Client.swift @%t/Client.cmd 2>&1 | %FileCheck %s --check-prefix=MISSING-CAS
// MISSING-CAS: error: CAS error encountered during loading object from CAS: missing CAS object for 'llvmcas://

// 9. Omitting docPath in a path-independent CAS explicit module map must not crash with an
//    empty MemoryBuffer identifier when diagnosing a malformed .swiftdoc blob.
// RUN: %{python} %t/helpers.py patch-map %t/map.json %t/bad-si.casid moduleDocCacheKey --drop-doc-path > %t/map-no-docpath.json
// RUN: llvm-cas make-blob --cas %t/cas --data %t/map-no-docpath.json > %t/map-no-docpath.casid
// RUN: not %target-swift-frontend-plain -emit-module -emit-module-path %t/ClientNoDocPath.swiftmodule \
// RUN:   -module-name Client -swift-version 5 -cache-compile-job -cas-path %t/cas \
// RUN:   -disable-implicit-swift-modules \
// RUN:   -disable-implicit-string-processing-module-import -disable-implicit-concurrency-module-import -parse-stdlib \
// RUN:   -explicit-swift-module-map-file @%t/map-no-docpath.casid \
// RUN:   %t/Client.swift @%t/Client.cmd 2>&1 | %FileCheck %s --check-prefix=BAD-DOC-CASID
// BAD-DOC-CASID: error: malformed compiled module: llvmcas://

// CACHE-MISS: remark: cache miss for input
// CACHE-HIT: remark: replay output file

//--- helpers.py
import json, sys

cmd = sys.argv[1]
if cmd == "check-missing-cas":
    casid = open(sys.argv[2]).read().strip()
    remarks = open(sys.argv[3]).read()
    expected = f"module 'BinaryDep' invalidated due to missing CAS input '{casid}'"
    assert expected in remarks, f"Expected {expected!r} in:\n{remarks}"
elif cmd == "patch-map":
    entries = json.load(open(sys.argv[2]))
    casid = open(sys.argv[3]).read().strip()
    field = sys.argv[4]
    drop_doc = "--drop-doc-path" in sys.argv[5:]
    for entry in entries:
        if entry["moduleName"] == "BinaryDep":
            if drop_doc:
                entry.pop("docPath", None)
            entry[field] = casid
    json.dump(entries, sys.stdout, indent=2)
else:
    raise SystemExit(f"unknown command: {cmd}")
//--- bad.swiftsourceinfo
not a swiftsourceinfo
//--- absent.blob
absent-sidecar-blob
//--- BinaryDep.swift
/// Doc comment on BinaryThing.
public struct BinaryThing {
  public init() {}
}

//--- TextualDep.swift
/// Doc comment on TextualThing.
public struct TextualThing {
  public init() {}
}

//--- Client.swift
@_exported import BinaryDep
@_exported import TextualDep

/// Doc comment on ClientThing.
public struct ClientThing {
  public var bin: BinaryThing
  public var txt: TextualThing
}
