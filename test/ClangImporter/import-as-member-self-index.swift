// RUN: %target-swift-frontend -typecheck -I %S%{fs-sep}Inputs%{fs-sep}custom-modules %s -verify -verify-additional-file %S%{fs-sep}Inputs%{fs-sep}custom-modules%{fs-sep}ImportAsMemberSelfIndex.h

// The 'self' index of an import-as-member function is stored in a limited
// number of bits; see ImportAsMemberStatus::MaxSelfIndex.

import ImportAsMemberSelfIndex

func use(_ s: IAMSelfIndex) {
  _ = s.lastSelfIndex
  _ = IAMSelfIndexBeyondLimit
  _ = s.beyondLimit // expected-error {{value of type 'IAMSelfIndex' has no member 'beyondLimit'}}
}
