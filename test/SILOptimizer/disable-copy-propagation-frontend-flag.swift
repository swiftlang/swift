// RUN: %target-swift-frontend %s \
// RUN:     -O \
// RUN:     -Xllvm -sil-print-pass-name \
// RUN:     -emit-ir \
// RUN:     -o /dev/null \
// RUN: 2>&1 | %FileCheck -check-prefix CHECK-CPUNSPEC-DHUNSPEC %s

// RUN: %target-swift-frontend %s \
// RUN:     -O \
// RUN:     -enable-destroy-hoisting=false \
// RUN:     -Xllvm -sil-print-pass-name \
// RUN:     -emit-ir \
// RUN:     -o /dev/null \
// RUN: 2>&1 | %FileCheck -check-prefix CHECK-CPUNSPEC-DHOFF %s

// RUN: %target-swift-frontend %s \
// RUN:     -O \
// RUN:     -enable-destroy-hoisting=true \
// RUN:     -Xllvm -sil-print-pass-name \
// RUN:     -emit-ir \
// RUN:     -o /dev/null \
// RUN: 2>&1 | %FileCheck -check-prefix CHECK-CPUNSPEC-DHON %s

// RUN: %target-swift-frontend %s \
// RUN:     -O \
// RUN:     -enable-copy-propagation=false \
// RUN:     -Xllvm -sil-print-pass-name \
// RUN:     -emit-ir \
// RUN:     -o /dev/null \
// RUN: 2>&1 | %FileCheck -check-prefix CHECK-CPOFF-DHUNSPEC %s

// RUN: %target-swift-frontend %s \
// RUN:     -O \
// RUN:     -enable-copy-propagation=false \
// RUN:     -enable-destroy-hoisting=false \
// RUN:     -Xllvm -sil-print-pass-name \
// RUN:     -emit-ir \
// RUN:     -o /dev/null \
// RUN: 2>&1 | %FileCheck -check-prefix CHECK-CPOFF-DHOFF %s

// RUN: %target-swift-frontend %s \
// RUN:     -O \
// RUN:     -enable-copy-propagation=false \
// RUN:     -enable-destroy-hoisting=true \
// RUN:     -Xllvm -sil-print-pass-name \
// RUN:     -emit-ir \
// RUN:     -o /dev/null \
// RUN: 2>&1 | %FileCheck -check-prefix CHECK-CPOFF-DHON %s

// RUN: %target-swift-frontend %s \
// RUN:     -O \
// RUN:     -enable-copy-propagation=optimizing \
// RUN:     -Xllvm -sil-print-pass-name \
// RUN:     -emit-ir \
// RUN:     -o /dev/null \
// RUN: 2>&1 | %FileCheck -check-prefix CHECK-CPON-DHUNSPEC %s

// RUN: %target-swift-frontend %s \
// RUN:     -O \
// RUN:     -enable-copy-propagation=optimizing \
// RUN:     -enable-destroy-hoisting=false \
// RUN:     -Xllvm -sil-print-pass-name \
// RUN:     -emit-ir \
// RUN:     -o /dev/null \
// RUN: 2>&1 | %FileCheck -check-prefix CHECK-CPON-DHOFF %s

// RUN: %target-swift-frontend %s \
// RUN:     -O \
// RUN:     -enable-copy-propagation=optimizing \
// RUN:     -enable-destroy-hoisting=true \
// RUN:     -Xllvm -sil-print-pass-name \
// RUN:     -emit-ir \
// RUN:     -o /dev/null \
// RUN: 2>&1 | %FileCheck -check-prefix CHECK-CPON-DHON %s

// CHECK-CPUNSPEC-DHUNSPEC: copy-propagation
// CHECK-CPUNSPEC-DHUNSPEC: destroy-addr-hoisting

// CHECK-CPUNSPEC-DHOFF: copy-propagation
// CHECK-CPUNSPEC-DHOFF-NOT: destroy-addr-hoisting

// CHECK-CPUNSPEC-DHON: copy-propagation
// CHECK-CPUNSPEC-DHON: destroy-addr-hoisting

// CHECK-CPOFF-DHUNSPEC-NOT: copy-propagation
// CHECK-CPOFF-DHUNSPEC-NOT: destroy-addr-hoisting

// CHECK-CPOFF-DHOFF-NOT: copy-propagation
// CHECK-CPOFF-DHOFF-NOT: destroy-addr-hoisting

// CHECK-CPOFF-DHON-NOT: copy-propagation
// CHECK-CPOFF-DHON: destroy-addr-hoisting

// CHECK-CPON-DHUNSPEC: copy-propagation
// CHECK-CPON-DHUNSPEC: destroy-addr-hoisting

// CHECK-CPON-DHOFF: copy-propagation
// CHECK-CPON-DHOFF-NOT: destroy-addr-hoisting

// CHECK-CPON-DHON: copy-propagation
// CHECK-CPON-DHON: destroy-addr-hoisting

func foo() {}
// RUN: %target-swift-frontend -enable-sil-opaque-values %s -O -Xllvm -sil-print-pass-name -emit-ir -o /dev/null > /dev/null
// RUN: %target-swift-frontend -enable-sil-opaque-values %s -O -enable-destroy-hoisting=false -Xllvm -sil-print-pass-name -emit-ir -o /dev/null > /dev/null
// RUN: %target-swift-frontend -enable-sil-opaque-values %s -O -enable-destroy-hoisting=true -Xllvm -sil-print-pass-name -emit-ir -o /dev/null > /dev/null
// RUN: %target-swift-frontend -enable-sil-opaque-values %s -O -enable-copy-propagation=false -Xllvm -sil-print-pass-name -emit-ir -o /dev/null > /dev/null
// RUN: %target-swift-frontend -enable-sil-opaque-values %s -O -enable-copy-propagation=false -enable-destroy-hoisting=false -Xllvm -sil-print-pass-name -emit-ir -o /dev/null > /dev/null
// RUN: %target-swift-frontend -enable-sil-opaque-values %s -O -enable-copy-propagation=false -enable-destroy-hoisting=true -Xllvm -sil-print-pass-name -emit-ir -o /dev/null > /dev/null
// RUN: %target-swift-frontend -enable-sil-opaque-values %s -O -enable-copy-propagation=optimizing -Xllvm -sil-print-pass-name -emit-ir -o /dev/null > /dev/null
// RUN: %target-swift-frontend -enable-sil-opaque-values %s -O -enable-copy-propagation=optimizing -enable-destroy-hoisting=false -Xllvm -sil-print-pass-name -emit-ir -o /dev/null > /dev/null
// RUN: %target-swift-frontend -enable-sil-opaque-values %s -O -enable-copy-propagation=optimizing -enable-destroy-hoisting=true -Xllvm -sil-print-pass-name -emit-ir -o /dev/null > /dev/null
