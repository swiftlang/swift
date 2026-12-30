//===--- KeyPathSymbolNameCache.h - Cache key path symbol names ---*- C++
//-*-===//
//
// This source file is part of the Swift.org open source project
//
// Copyright (c) 2014 - 2026 Apple Inc. and the Swift project authors
// Licensed under Apache License v2.0 with Runtime Library Exception
//
// See https://swift.org/LICENSE.txt for license information
// See https://swift.org/CONTRIBUTORS.txt for the list of Swift project authors
//
//===----------------------------------------------------------------------===//

#ifndef SWIFT_RUNTIME_KEYPATHSYMBOLNAMECACHE_H
#define SWIFT_RUNTIME_KEYPATHSYMBOLNAMECACHE_H

#include <TargetConditionals.h>

#if TARGET_OS_OSX
#include <array>
#include <crt_externs.h>
#include <cstdint>
#include <cstdlib>
#include <cstring>
#include <dlfcn.h>
#include <memory>
#include <mutex>

namespace swift {

/// Cache symbol names only for the main executable, which cannot be unloaded.
/// In particular, never cache a name from a dylib that can be unmapped and
/// replaced with another image at the same address.
class KeyPathSymbolNameCache {
  static constexpr size_t EntryCount = 256;
  static constexpr size_t MaxNameLength = 4096;

  struct FreeName {
    void operator()(char *name) const { free(name); }
  };

  struct Entry {
    const void *Address = nullptr;
    std::unique_ptr<char, FreeName> Name;
  };

  std::array<Entry, EntryCount> Entries{};
  std::mutex Mutex;

public:
  using Lookup = int (*)(const void *, Dl_info *);

  /// Returns a malloc-allocated name, or nullptr, as the runtime API does.
  char *copySymbolName(const void *address, Lookup lookup = dladdr) {
    if (!address)
      return nullptr;

    const auto bits = reinterpret_cast<uintptr_t>(address);
    auto &entry = Entries[((bits >> 2) ^ (bits >> 12)) % EntryCount];
    {
      std::lock_guard<std::mutex> guard(Mutex);
      if (entry.Address == address)
        return strdup(entry.Name.get());
    }

    // Do not call into dyld while holding the cache lock.
    Dl_info info{};
    if (!lookup(address, &info) || !info.dli_sname)
      return nullptr;

    auto *name = strdup(info.dli_sname);
    if (name && info.dli_fbase == _NSGetMachExecuteHeader() &&
        strlen(name) <= MaxNameLength) {
      std::unique_ptr<char, FreeName> cachedName(strdup(name));
      if (cachedName) {
        std::lock_guard<std::mutex> guard(Mutex);
        entry.Name = std::move(cachedName);
        entry.Address = address;
      }
    }
    return name;
  }
};

} // namespace swift
#endif // TARGET_OS_OSX
#endif // SWIFT_RUNTIME_KEYPATHSYMBOLNAMECACHE_H
