// The resource directory's parent module map (which declares SwiftShims,
// SwiftPlatform, etc.) is normally found implicitly via `-isystem
// <resource-dir>`. When the client disables implicit module maps, the
// ClangImporter has to name it explicitly.

// RUN: %empty-directory(%t)
// RUN: %empty-directory(%t/resource)
// RUN: touch %t/resource/module.modulemap

// RUN: %swift_frontend_plain -typecheck -parse-stdlib -resource-dir %t/resource -dump-clang-diagnostics %s -Xcc -fno-implicit-module-maps 2>&1 | %FileCheck %s --check-prefix=EXPLICIT
// EXPLICIT: '-fmodule-map-file={{.*}}resource{{/|\\\\}}module.modulemap'

// The last of -f[no-]implicit-module-maps wins.
// RUN: %swift_frontend_plain -typecheck -parse-stdlib -resource-dir %t/resource -dump-clang-diagnostics %s -Xcc -fno-implicit-module-maps -Xcc -fimplicit-module-maps 2>&1 | %FileCheck %s --check-prefix=IMPLICIT

// With implicit module maps enabled, don't change the Clang invocation.
// RUN: %swift_frontend_plain -typecheck -parse-stdlib -resource-dir %t/resource -dump-clang-diagnostics %s 2>&1 | %FileCheck %s --check-prefix=IMPLICIT
// IMPLICIT-NOT: -fmodule-map-file={{.*}}resource{{/|\\\\}}module.modulemap

// No module map in the resource directory: nothing to add.
// RUN: rm %t/resource/module.modulemap
// RUN: %swift_frontend_plain -typecheck -parse-stdlib -resource-dir %t/resource -dump-clang-diagnostics %s -Xcc -fno-implicit-module-maps 2>&1 | %FileCheck %s --check-prefix=IMPLICIT
