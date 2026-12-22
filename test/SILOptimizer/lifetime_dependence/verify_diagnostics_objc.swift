// RUN: %target-swift-frontend -primary-file %s -parse-as-library -emit-sil \
// RUN:   -import-objc-header "%S/Inputs/verify_diagnostics_objc_header.h" \
// RUN:   -o /dev/null \
// RUN:   -verify \
// RUN:   -verify-additional-file "%S/Inputs/verify_diagnostics_objc_header.h" \
// RUN:   -sil-verify-all \
// RUN:   -module-name test

// REQUIRES: objc_interop

func test() {
  let _ = TakeNoEscapeBlock { }
}
// RUN: %target-swift-frontend -enable-sil-opaque-values -primary-file %s -parse-as-library -emit-sil -import-objc-header "%S/Inputs/verify_diagnostics_objc_header.h" -o /dev/null -verify -verify-additional-file "%S/Inputs/verify_diagnostics_objc_header.h" -sil-verify-all -module-name test
