// {"kind":"typecheck","signature":"(anonymous namespace)::Verifier::verifyChecked(swift::AbstractStorageDecl*)","signatureNext":"Verifier::walkToDeclPost"}
// RUN: not --crash %target-swift-frontend -typecheck %s
struct a {
  subscript() -> UnsafeRawPointer {
    mutating _read {
    }
    nonmutating _modify {
    }
  }
}
