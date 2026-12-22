#if FLAG_1
#if compiler(>=5)
func modern() {}
#else
func legacy() {}
#endif
#endif

#if compiler(>=99)
#if FLAG_1
func future() {}
#endif
#else
func current() {}
#endif

// Clauses inside an inactive clause aren't reported, including ones with a version check.

// RUN: %sourcekitd-test -req=active-regions %s -- -module-name active_regions %s | %FileCheck -check-prefix=CHECK1 %s
// CHECK1: START IF CONFIGS
// CHECK1-NEXT: 1:1 - inactive
// CHECK1-NEXT: 9:1 - inactive
// CHECK1-NEXT: 13:1 - active
// CHECK1-NEXT: END IF CONFIGS

// RUN: %sourcekitd-test -req=active-regions %s -- -D FLAG_1 -module-name active_regions %s | %FileCheck -check-prefix=CHECK2 %s
// CHECK2: START IF CONFIGS
// CHECK2-NEXT: 1:1 - active
// CHECK2-NEXT: 2:1 - active
// CHECK2-NEXT: 4:1 - inactive
// CHECK2-NEXT: 9:1 - inactive
// CHECK2-NEXT: 13:1 - active
// CHECK2-NEXT: END IF CONFIGS
