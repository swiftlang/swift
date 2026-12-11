// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// Members of a C++ namespace reopened across several Clang modules are found
// through the lookup tables of the modules that own each redeclaration.
// Importing the namespace does not add its members to a lookup table.

// Build the PCMs first so that the second invocation only reads them.
// RUN: %target-swift-frontend -typecheck -verify -I %t/Inputs %t/main.swift \
// RUN:   -cxx-interoperability-mode=default -module-cache-path %t/cache

// RUN: %empty-directory(%t/stats)
// RUN: %target-swift-frontend -typecheck -verify -I %t/Inputs %t/main.swift \
// RUN:   -cxx-interoperability-mode=default -module-cache-path %t/cache \
// RUN:   -stats-output-dir %t/stats -print-zero-stats
// RUN: %{python} %utils/process-stats-dir.py --evaluate 'ClangNamespaceMembersAddedToLookupTable == 0' %t/stats
// RUN: %{python} %utils/process-stats-dir.py --evaluate 'ClangNamespaceMemberLookupMatched > 0' %t/stats

//--- Inputs/module.modulemap
module First {
  header "first.h"
  requires cplusplus
}
module Second {
  header "second.h"
  requires cplusplus
}

//--- Inputs/first.h
namespace ns {
inline int fromFirst() { return 1; }
struct FirstStruct {
  int value() const { return 2; }
};
namespace nested {
inline int nestedFromFirst() { return 3; }
}
inline namespace v1 {
inline int fromInlineNamespace() { return 4; }
}
} // namespace ns

//--- Inputs/second.h
namespace ns {
inline int fromSecond() { return 5; }
struct SecondStruct {
  int value() const { return 6; }
};
namespace nested {
inline int nestedFromSecond() { return 7; }
}
} // namespace ns

//--- main.swift
import First
import Second

func use() {
  let _: CInt = ns.fromFirst()
  let _: CInt = ns.fromSecond()
  let _: CInt = ns.FirstStruct().value()
  let _: CInt = ns.SecondStruct().value()
  let _: CInt = ns.nested.nestedFromFirst()
  let _: CInt = ns.nested.nestedFromSecond()
  let _: CInt = ns.fromInlineNamespace()
  let _: CInt = ns.v1.fromInlineNamespace()
}

func missing() {
  _ = ns.doesNotExist() // expected-error {{type 'ns' has no member 'doesNotExist'}}
}
