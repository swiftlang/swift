//===--- KeyPathSymbolNameCache.cpp - Key path symbol cache tests
//-----------===//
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

#if defined(__APPLE__)
#include <TargetConditionals.h>
#if TARGET_OS_OSX
#include "runtime/KeyPathSymbolNameCache.h"
#include "gtest/gtest.h"
#include <atomic>
#include <memory>
#include <string>
#include <thread>
#include <vector>

using namespace swift;

namespace {
std::atomic<unsigned> Lookups{0};
const void *AddressA = reinterpret_cast<const void *>(0x1000);
const void *AddressB = reinterpret_cast<const void *>(0x1400);
const char *DynamicName = "first-dylib";

int lookupMain(const void *address, Dl_info *info) {
  ++Lookups;
  info->dli_fbase = _NSGetMachExecuteHeader();
  info->dli_sname = address == AddressA ? "symbol-a" : "symbol-b";
  return 1;
}

int lookupDynamic(const void *, Dl_info *info) {
  ++Lookups;
  info->dli_fbase = reinterpret_cast<void *>(0x2000);
  info->dli_sname = DynamicName;
  return 1;
}

int lookupMissing(const void *, Dl_info *) {
  ++Lookups;
  return 0;
}

int lookupOversized(const void *, Dl_info *info) {
  ++Lookups;
  static const std::string name(4097, 'a');
  info->dli_fbase = _NSGetMachExecuteHeader();
  info->dli_sname = name.c_str();
  return 1;
}

using Name = std::unique_ptr<char, decltype(&free)>;
Name copy(KeyPathSymbolNameCache &cache, const void *address,
          KeyPathSymbolNameCache::Lookup lookup) {
  return Name(cache.copySymbolName(address, lookup), free);
}
} // namespace

TEST(KeyPathSymbolNameCache, CachesMainExecutable) {
  KeyPathSymbolNameCache cache;
  Lookups = 0;
  auto first = copy(cache, AddressA, lookupMain);
  auto second = copy(cache, AddressA, lookupMain);
  ASSERT_NE(first, nullptr);
  ASSERT_NE(second, nullptr);
  EXPECT_NE(first.get(), second.get());
  EXPECT_STREQ(first.get(), "symbol-a");
  EXPECT_STREQ(second.get(), "symbol-a");
  EXPECT_EQ(Lookups, 1u);
}

TEST(KeyPathSymbolNameCache, ReplacesCollidingEntry) {
  KeyPathSymbolNameCache cache;
  Lookups = 0;
  EXPECT_STREQ(copy(cache, AddressA, lookupMain).get(), "symbol-a");
  EXPECT_STREQ(copy(cache, AddressB, lookupMain).get(), "symbol-b");
  EXPECT_STREQ(copy(cache, AddressA, lookupMain).get(), "symbol-a");
  EXPECT_EQ(Lookups, 3u);
}

TEST(KeyPathSymbolNameCache, DoesNotCacheUnloadableImage) {
  KeyPathSymbolNameCache cache;
  Lookups = 0;
  DynamicName = "first-dylib";
  auto first = copy(cache, AddressA, lookupDynamic);
  DynamicName = "second-dylib";
  auto second = copy(cache, AddressA, lookupDynamic);
  EXPECT_STREQ(first.get(), "first-dylib");
  EXPECT_STREQ(second.get(), "second-dylib");
  EXPECT_EQ(Lookups, 2u);
}

TEST(KeyPathSymbolNameCache, DoesNotCacheMissingOrOversizedNames) {
  KeyPathSymbolNameCache cache;
  Lookups = 0;
  EXPECT_EQ(copy(cache, AddressA, lookupMissing), nullptr);
  EXPECT_EQ(copy(cache, AddressA, lookupMissing), nullptr);
  EXPECT_EQ(Lookups, 2u);
  auto first = copy(cache, AddressA, lookupOversized);
  auto second = copy(cache, AddressA, lookupOversized);
  ASSERT_NE(first, nullptr);
  ASSERT_NE(second, nullptr);
  EXPECT_EQ(strlen(first.get()), 4097u);
  EXPECT_STREQ(first.get(), second.get());
  EXPECT_EQ(Lookups, 4u);
}

TEST(KeyPathSymbolNameCache, ConcurrentMainExecutableLookups) {
  KeyPathSymbolNameCache cache;
  Lookups = 0;
  std::atomic<bool> valid{true};
  std::vector<std::thread> threads;
  for (int i = 0; i < 8; ++i) {
    threads.emplace_back([&] {
      for (int j = 0; j < 1000; ++j) {
        auto name = copy(cache, AddressA, lookupMain);
        if (!name || strcmp(name.get(), "symbol-a") != 0)
          valid = false;
      }
    });
  }
  for (auto &thread : threads)
    thread.join();
  EXPECT_TRUE(valid);
  EXPECT_GE(Lookups, 1u);
  EXPECT_LE(Lookups, 8u);
}
#endif // TARGET_OS_OSX
#endif // defined(__APPLE__)
