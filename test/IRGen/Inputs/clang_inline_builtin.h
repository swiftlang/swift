// GNU inline semantics (`extern inline` with the gnu_inline attribute) provide
// an inline body for a function while the symbol keeps referring to an
// external definition, which can be different.
//
// C standard library functions are special because they are also callable as
// builtins (e.g. __builtin_memcpy), which are expected to call the external
// definition. Clang calls a function with such a definition an "inline builtin"
// (see FunctionDecl::isInlineBuiltinDeclaration) and emits its body into a
// private `<name>.inline` clone, so that the body can call the builtin without
// recursing into itself. This is a broadly accepted way to implement
// _FORTIFY_SOURCE in C standard libraries.

#include <stddef.h>

#define GNU_INLINE                                                             \
  __attribute__((__gnu_inline__, __always_inline__)) extern __inline__

void *memcpy(void *, const void *, size_t);

GNU_INLINE void *memcpy(void *dst, const void *src, size_t n) {
  return __builtin_memcpy(dst, src, n);
}

// Not a builtin: the GNU inline body is emitted under the function's own name.
int testFunction(int);

GNU_INLINE int testFunction(int x) { return x + 1; }
