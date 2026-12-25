// UNSUPPORTED: OS=windows-msvc

// A prefix map for the prefix which a file's path has in common with the
// compilation directory applies to the file's directory.
// RUN: %target-swift-frontend -emit-ir -g %s -o - \
// RUN:   -file-compilation-dir /work/build \
// RUN:   -debug-prefix-map /work=/W \
// RUN:   | %FileCheck %s --check-prefix=COMMON

// The same when the map makes that directory relative.
// RUN: %target-swift-frontend -emit-ir -g %s -o - \
// RUN:   -file-compilation-dir /work/build \
// RUN:   -debug-prefix-map /work=. \
// RUN:   | %FileCheck %s --check-prefix=RELATIVE

// A prefix map for a directory below that common prefix applies to the file's
// path.
// RUN: %target-swift-frontend -emit-ir -g %s -o - \
// RUN:   -file-compilation-dir /work/build \
// RUN:   -debug-prefix-map /work/src=/SRC \
// RUN:   | %FileCheck %s --check-prefix=BELOW

// The same when only the root is in common.
// RUN: %target-swift-frontend -emit-ir -g %s -o - \
// RUN:   -file-compilation-dir /elsewhere/build \
// RUN:   -debug-prefix-map /work/src=/SRC \
// RUN:   | %FileCheck %s --check-prefix=BELOW

// The same for files on disk, the file being compiled among them.
// RUN: %empty-directory(%t)
// RUN: mkdir -p %t/src %t/build
// RUN: echo 'public func main() {}' > %t/src/main.swift
// RUN: echo 'public func other() {}' > %t/src/other.swift
// RUN: %target-swift-frontend -emit-ir -g -module-name main \
// RUN:   -file-compilation-dir %t/build \
// RUN:   -debug-prefix-map %t/src=/SRC -debug-prefix-map %t/build=/BUILD \
// RUN:   %t/src/main.swift %t/src/other.swift -o - \
// RUN:   | %FileCheck %s --check-prefix=DISK -implicit-check-not='filename: "src/'

#sourceLocation(file: "/work/src/a.swift", line: 1)
public func a() {}
#sourceLocation()

// COMMON: !DIFile(filename: "src/a.swift", directory: "/W")

// RELATIVE: !DIFile(filename: "src/a.swift", directory: ".")

// BELOW-NOT: src/a.swift
// BELOW: !DIFile(filename: "/SRC/a.swift", directory: "")
// BELOW-NOT: src/a.swift

// DISK-DAG: !DIFile(filename: "/SRC/main.swift", directory: "/BUILD")
// DISK-DAG: !DIFile(filename: "/SRC/main.swift", directory: "")
// DISK-DAG: !DIFile(filename: "/SRC/other.swift", directory: "")
