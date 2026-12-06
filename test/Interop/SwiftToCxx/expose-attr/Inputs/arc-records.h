#pragma once
#include <objc/objc.h>

// A plain struct with strong references. Clang treats it as trivial for
// calls, so it crosses @objc and @_expose(Cxx) boundaries directly.
struct ARCPointInfo {
  id _Nullable object;
  double x;
  double y;
};

#if __cplusplus
// A polymorphic record whose only non-triviality is its __strong field.
// It is address-only, so it crosses @objc and @_expose(Cxx) boundaries
// indirectly (sret) with destruction through the C++ special members.
struct PolyARCBox {
  virtual void anchor() {}
  id _Nullable object;
  int tag;
};
PolyARCBox makePoly();
#endif
