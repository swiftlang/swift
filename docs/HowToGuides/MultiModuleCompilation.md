# Compiling Multiple Swift Modules by Hand

To reproduce a compiler bug across a module boundary, build a small library
and a client in an empty directory. Run the commands below from that directory
with the version of `swiftc` you want to test.

## Create the sources

Save this function in `Greeting.swift`. It must be public so the client can
call it.

```swift
public func greet(_ name: String) -> String {
  "Hello, \(name)!"
}
```

Save the client in `main.swift`.

```swift
import Greeting

print(greet("World"))
```

## Build the library and client

The client needs two outputs from the library build. The compiler reads
`Greeting.swiftmodule` to resolve the import, and the linker uses the dynamic
library to resolve the call to `greet`.

```sh
mkdir -p build
case "$(uname -s)" in
  Darwin) library=build/libGreeting.dylib ;;
  Linux)  library=build/libGreeting.so ;;
esac
swiftc Greeting.swift -module-name Greeting -emit-library -o "$library" \
  -emit-module-path build/Greeting.swiftmodule
```

Compile the client with `-I` pointing to the directory containing the module.
Link the resulting object file with `-L` pointing to the library directory
and `-lGreeting` selecting the library.

```sh
swiftc main.swift -I build -emit-object -o build/main.o
swiftc build/main.o -L build -lGreeting -o build/hello
```

## Run the executable

Tell the dynamic loader where to find the library. The executable should
print `Hello, World!`.

On macOS, run

```sh
DYLD_LIBRARY_PATH="$PWD/build" ./build/hello
```

On Linux, run

```sh
LD_LIBRARY_PATH="$PWD/build" ./build/hello
```

To test a locally built Swift runtime, add the directory containing
`libswiftCore.dylib` or `libswiftCore.so` to the corresponding search path.
For example, on macOS, replace `/path/to/lib/swift/macosx` with the directory
from your build.

```sh
DYLD_LIBRARY_PATH="$PWD/build:/path/to/lib/swift/macosx" ./build/hello
```
