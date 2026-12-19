// RUN: %empty-directory(%t)
// RUN: %empty-directory(%t/module-cache)
// RUN: %empty-directory(%t/mods)
// RUN: %empty-directory(%t/mods/TextualMod.swiftmodule)
// RUN: split-file %s %t

// Build a binary module with .swiftdoc and .swiftsourceinfo.
// RUN: %target-swift-frontend -emit-module %t/BinaryMod.swift -module-name BinaryMod \
// RUN:   -emit-module-path %t/mods/BinaryMod.swiftmodule \
// RUN:   -emit-module-doc-path %t/mods/BinaryMod.swiftdoc \
// RUN:   -emit-module-source-info-path %t/mods/BinaryMod.swiftsourceinfo \
// RUN:   -disable-implicit-string-processing-module-import -disable-implicit-concurrency-module-import

// Build a textual interface module with .swiftdoc and .swiftsourceinfo.
// RUN: %target-swift-frontend -emit-module %t/TextualMod.swift -module-name TextualMod \
// RUN:   -enable-library-evolution \
// RUN:   -emit-module-path %t/mods/TextualMod.swiftmodule/%target-swiftmodule-name \
// RUN:   -emit-module-interface-path %t/mods/TextualMod.swiftmodule/%target-swiftinterface-name \
// RUN:   -emit-module-doc-path %t/mods/TextualMod.swiftmodule/%target-swiftdoc-name \
// RUN:   -emit-module-source-info-path %t/mods/TextualMod.swiftmodule/%target-swiftsourceinfo-name \
// RUN:   -disable-implicit-string-processing-module-import -disable-implicit-concurrency-module-import
// RUN: rm %t/mods/TextualMod.swiftmodule/%target-swiftmodule-name

// Initial scan, serializing the scanner cache.
// RUN: %target-swift-frontend -scan-dependencies -Rdependency-scan-cache \
// RUN:   -serialize-dependency-scan-cache -dependency-scan-cache-path %t/cache.moddepcache \
// RUN:   -module-cache-path %t/module-cache %t/Client.swift -o %t/deps_initial.json \
// RUN:   -I %t/mods -module-name Client \
// RUN:   -disable-implicit-string-processing-module-import -disable-implicit-concurrency-module-import

// 1. Touch BinaryMod.swiftdoc -> only BinaryMod must be invalidated.
// RUN: sleep 1
// RUN: touch %t/mods/BinaryMod.swiftdoc
// RUN: %target-swift-frontend -scan-dependencies -Rdependency-scan-cache \
// RUN:   -load-dependency-scan-cache -validate-prior-dependency-scan-cache \
// RUN:   -serialize-dependency-scan-cache -dependency-scan-cache-path %t/cache.moddepcache \
// RUN:   -module-cache-path %t/module-cache %t/Client.swift -o %t/deps_bin_doc.json \
// RUN:   -I %t/mods -module-name Client \
// RUN:   -disable-implicit-string-processing-module-import -disable-implicit-concurrency-module-import \
// RUN:   2> %t/remarks_bin_doc.txt
// RUN: %FileCheck %s --check-prefix=BIN-DOC \
// RUN:   --implicit-check-not="module 'TextualMod' invalidated" \
// RUN:   < %t/remarks_bin_doc.txt

// 2. Touch TextualMod.swiftsourceinfo -> only TextualMod must be invalidated.
// RUN: sleep 1
// RUN: touch %t/mods/TextualMod.swiftmodule/%target-swiftsourceinfo-name
// RUN: %target-swift-frontend -scan-dependencies -Rdependency-scan-cache \
// RUN:   -load-dependency-scan-cache -validate-prior-dependency-scan-cache \
// RUN:   -serialize-dependency-scan-cache -dependency-scan-cache-path %t/cache.moddepcache \
// RUN:   -module-cache-path %t/module-cache %t/Client.swift -o %t/deps_text_si.json \
// RUN:   -I %t/mods -module-name Client \
// RUN:   -disable-implicit-string-processing-module-import -disable-implicit-concurrency-module-import \
// RUN:   2> %t/remarks_text_si.txt
// RUN: %FileCheck %s --check-prefix=TEXT-SI \
// RUN:   --implicit-check-not="module 'BinaryMod' invalidated" \
// RUN:   < %t/remarks_text_si.txt

// 3. Delete BinaryMod.swiftdoc -> only BinaryMod must be invalidated.
// RUN: rm %t/mods/BinaryMod.swiftdoc
// RUN: %target-swift-frontend -scan-dependencies -Rdependency-scan-cache \
// RUN:   -load-dependency-scan-cache -validate-prior-dependency-scan-cache \
// RUN:   -serialize-dependency-scan-cache -dependency-scan-cache-path %t/cache.moddepcache \
// RUN:   -module-cache-path %t/module-cache %t/Client.swift -o %t/deps_rm_doc.json \
// RUN:   -I %t/mods -module-name Client \
// RUN:   -disable-implicit-string-processing-module-import -disable-implicit-concurrency-module-import \
// RUN:   2> %t/remarks_rm_doc.txt
// RUN: %FileCheck %s --check-prefix=BIN-DOC \
// RUN:   --implicit-check-not="module 'TextualMod' invalidated" \
// RUN:   < %t/remarks_rm_doc.txt

// BIN-DOC: remark: Incremental module scan: Dependency info for module 'BinaryMod' invalidated due to a modified input since last scan: {{.*}}BinaryMod.swiftdoc

// TEXT-SI: remark: Incremental module scan: Dependency info for module 'TextualMod' invalidated due to a modified input since last scan: {{.*}}swiftsourceinfo

//--- BinaryMod.swift
/// Binary doc.
public func binaryFunc() {}

//--- TextualMod.swift
/// Textual doc.
public func textualFunc() {}

//--- Client.swift
import BinaryMod
import TextualMod
