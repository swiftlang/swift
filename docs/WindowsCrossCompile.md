# Cross-compiling Swift for Windows with `clang`

This document describes how to cross compile Swift for Windows on a non-Windows
host. For more context on the status of Swift on Windows in general, see
[Getting Started with Swift on Windows](./Windows.md)

## Building a Swift project for Windows from Linux (or macOS)

The Swift compiler can build executables, DLLs and static libraries for
Windows on a non-Windows host. You need three things:

1. **A Swift toolchain for the host**, together with `clang` and `lld-link`
   (from the Swift toolchain or from your distribution's LLVM packages)
   available on `PATH`, next to `swiftc`, or in the `-tools-directory`.
2. **A Swift SDK for Windows**: the standard library and runtime built for the
   Windows target (`Swift.swiftmodule`, `swiftCore.lib`, `swiftrt.obj`, ...).
   This is the `Windows.sdk` directory shipped in the Windows toolchain
   (`Platforms/Windows.platform/Developer/SDKs/Windows.sdk`), which can be
   copied to the host, or one built as described in the
   [section below](#building-the-swift-sdk-for-windows).
3. **The Windows SDK and the Visual C++ tools** (headers and import libraries
   such as `ucrt.lib`, `msvcrt.lib` and `kernel32.lib`). These are subject to
   Microsoft's license terms. One way to obtain them on a non-Windows host is
   [`xwin`](https://github.com/Jake-Shadle/xwin):

   ```bash
   xwin --accept-license --arch x86_64,aarch64 \
     splat --use-winsysroot-style --preserve-ms-arch-notation --output /opt/winsysroot
   ```

   On case-sensitive file systems, the headers and libraries must also be
   reachable with the spellings used by `#include` directives and by
   `/DEFAULTLIB` directives; `xwin splat` creates the needed symbolic links.
   Note that the Universal C Runtime that `xwin` currently installs is too old;
   see [below](#1-point-the-build-at-the-windows-sdk-and-the-visual-c-tools)
   for how to replace it.

Then pass the location of each of these to `swiftc`:

```bash
WINSYSROOT=/opt/winsysroot
swiftc -target x86_64-unknown-windows-msvc \
  -sdk /path/to/Windows.sdk \
  -windows-sdk-root "${WINSYSROOT}/Windows Kits/10" \
  -windows-sdk-version 10.0.22621.0 \
  -visualc-tools-root "${WINSYSROOT}/VC/Tools/MSVC/14.40.33807" \
  main.swift -o main.exe
```

`-windows-sdk-version` may be omitted to use the newest Windows SDK found
under `-windows-sdk-root`. `-visualc-tools-root` names a specific toolset
directory (the one that contains `include` and `lib`).

The options are used for:

* **Compiling**: the frontend uses them to find the C runtime and Windows SDK
  headers, and overlays Swift's module maps (`ucrt.modulemap`,
  `winsdk.modulemap`, `vcruntime.modulemap`, ...) from `<sdk>/usr/share` onto
  them, so that C modules such as `ucrt` and `WinSDK` can be imported.
* **Linking**: the driver forwards them to `clang` as
  `-Xmicrosoft-windows-sdk-root`, `-Xmicrosoft-windows-sdk-version`,
  `-Xmicrosoft-visualc-tools-root` and `-Xmicrosoft-visualc-tools-version`, so
  that the import libraries are found.

When not running on Windows, the driver uses LLVM's tools instead of the
Microsoft ones, which are only available on Windows:

* executables and DLLs are linked with `lld-link` (via `clang -fuse-ld=lld`)
  rather than `link.exe`;
* static libraries (`-emit-library -static`) are created with
  `lld-link /lib` rather than `lib.exe` (`link /lib`).

An explicit `-use-ld=` always takes precedence. If `-tools-directory` is given,
the linker and the librarian are looked up in that directory first.

If the Swift SDK for Windows was built without Concurrency, also pass
`-Xfrontend -disable-implicit-concurrency-module-import`.

The resulting binaries depend on the Swift runtime DLLs (`swiftCore.dll`,
...), which need to be deployed next to the executable or be on the `Path`
on the Windows machine, unless `-static-stdlib` is used.

> **Note:** the cross-compilation support described in this section is
> implemented in the C++ driver that is part of this repository. To use it
> with a toolchain whose `swiftc` is the
> [new driver](https://github.com/swiftlang/swift-driver), pass
> `-disallow-use-new-driver` or set `SWIFT_USE_OLD_DRIVER=1`.

## Building the Swift SDK for Windows

The Swift runtime and standard library for Windows can be built on a
non-Windows host with a Swift toolchain built for that host (for example with
`utils/build-script`), using a separate, standard-library-only CMake build.

### 1. Point the build at the Windows SDK and the Visual C++ tools

The build reads the same variables as a Visual Studio developer prompt:

```bash
export VCToolsInstallDir=/opt/winsysroot/VC/Tools/MSVC/14.44.17.14
export UniversalCRTSdkDir="/opt/winsysroot/Windows Kits/10"
export WindowsSdkDir="/opt/winsysroot/Windows Kits/10"
export UCRTVersion=10.0.26100
export WindowsSDKVersion=10.0.26100
```

The Universal C Runtime must be the one that ships with the Windows SDK. The
standalone UCRT package that `xwin` currently downloads is the original
10.0.10240 release, which predates headers such as `corecrt_math.h` that the
`ucrt` module requires. If `Include/<version>/ucrt/corecrt_math.h` is missing,
replace `Include/<version>/ucrt` and `Lib/<version>/ucrt` with the contents of
the Windows SDK's `Universal CRT Headers Libraries and Sources` installer (it
can be unpacked with `msiextract` from `msitools`).

The Swift module maps for the C runtime and the Windows SDK do not need to be
copied into the SDK: the build overlays them with a virtual file system.

### 2. Configure the standard library build

`BUILD` refers to the build directory of the host toolchain.

```bash
cmake -G Ninja /path/to/swift \
  -DCMAKE_BUILD_TYPE=Release \
  -DCMAKE_INSTALL_PREFIX=/usr \
  -DCMAKE_C_COMPILER=${BUILD}/llvm-linux-x86_64/bin/clang \
  -DCMAKE_CXX_COMPILER=${BUILD}/llvm-linux-x86_64/bin/clang++ \
  -DCMAKE_AR=${BUILD}/llvm-linux-x86_64/bin/llvm-ar \
  -DCMAKE_RANLIB=${BUILD}/llvm-linux-x86_64/bin/llvm-ranlib \
  -DLLVM_DIR=${BUILD}/llvm-linux-x86_64/lib/cmake/llvm \
  -DClang_DIR=${BUILD}/llvm-linux-x86_64/lib/cmake/clang \
  -DSWIFT_PATH_TO_CMARK_SOURCE=/path/to/cmark \
  -DSWIFT_PATH_TO_CMARK_BUILD=${BUILD}/cmark-linux-x86_64 \
  -DSWIFT_NATIVE_LLVM_TOOLS_PATH=${BUILD}/llvm-linux-x86_64/bin \
  -DSWIFT_NATIVE_CLANG_TOOLS_PATH=${BUILD}/llvm-linux-x86_64/bin \
  -DSWIFT_NATIVE_SWIFT_TOOLS_PATH=${BUILD}/swift-linux-x86_64/bin \
  -DSWIFT_INCLUDE_TOOLS=OFF -DSWIFT_INCLUDE_TESTS=OFF -DSWIFT_INCLUDE_DOCS=OFF \
  -DSWIFT_BUILD_REMOTE_MIRROR=OFF -DSWIFT_BUILD_SWIFT_SYNTAX=OFF \
  -DSWIFT_BUILD_DYNAMIC_STDLIB=ON -DSWIFT_BUILD_STATIC_STDLIB=OFF \
  -DSWIFT_BUILD_DYNAMIC_SDK_OVERLAY=ON \
  -DSWIFT_HOST_VARIANT_SDK=LINUX -DSWIFT_HOST_VARIANT_ARCH=x86_64 \
  -DSWIFT_SDKS=WINDOWS -DSWIFT_SDK_WINDOWS_ARCHITECTURES=x86_64 \
  -DSWIFT_PRIMARY_VARIANT_SDK=WINDOWS -DSWIFT_PRIMARY_VARIANT_ARCH=x86_64 \
  -DSWIFT_ENABLE_EXPERIMENTAL_CONCURRENCY=OFF \
  -DSWIFT_ENABLE_EXPERIMENTAL_DISTRIBUTED=OFF -DSWIFT_ENABLE_DISPATCH=OFF \
  -DSWIFT_ENABLE_BACKTRACING=OFF -DSWIFT_ENABLE_RUNTIME_MODULE=OFF \
  -DSWIFT_ENABLE_EXPERIMENTAL_CXX_INTEROP=OFF -DSWIFT_BUILD_STDLIB_CXX_MODULE=OFF \
  -DSWIFT_SHOULD_BUILD_EMBEDDED_STDLIB=OFF -DSWIFT_STDLIB_BUILD_PRIVATE=OFF \
  -DSWIFT_USE_LINKER=lld
```

Concurrency (and Distributed) are disabled here because their Windows runtime
depends on libdispatch, which would need to be cross-compiled for Windows
first.

### 3. Build and install

```bash
ninja
DESTDIR=/path/to/Windows.sdk ninja install
```

This produces the same layout as the `Windows.sdk` shipped with the Windows
toolchain: the Swift modules, import libraries, DLLs and `swiftrt.obj` in
`usr/lib/swift/windows`, and the module maps for the C runtime and the
Windows SDK in `usr/share`. Pass this directory to `swiftc` with `-sdk`, as
described above.
