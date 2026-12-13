# Embedded Swift skipping non-embedded modules (NonEmbeddedModuleSkipped)

Warnings that indicate that Embedded Swift skipped a Swift module that was built without Embedded Swift, and loaded the Clang module with the same name instead.


## Overview

A Swift module built without Embedded Swift cannot be used from Embedded Swift code, because the two compilation modes are not compatible. Usually, importing such a module is an error:

```
error: module 'MyLibrary' cannot be imported in embedded Swift mode
```

However, some Swift modules are overlays: they share a name with a Clang module, re-export it, and add Swift declarations on top of it. Many system modules work this way, which layers Swift APIs over the C headers of the SDK. When Embedded Swift finds an overlay that was built without Embedded Swift, it skips the overlay and loads the underlying Clang module by itself, and emits a warning:

```
warning: skipping non-embedded Swift module 'Darwin' and loading underlying Clang module instead [#NonEmbeddedModuleSkipped]
```

The C declarations from the Clang module remain available, but the Swift declarations that the overlay adds are not. If the Embedded Swift code only needs the C declarations, the warning can be ignored. If it needs the declarations from the overlay, build the overlay with Embedded Swift and make that build available on the search paths instead.
