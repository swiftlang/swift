//===--- AvailabilityContextTests.cpp - Tests for AvailabilityContext -----===//
//
// This source file is part of the Swift.org open source project
//
// Copyright (c) 2025 Apple Inc. and the Swift project authors
// Licensed under Apache License v2.0 with Runtime Library Exception
//
// See https://swift.org/LICENSE.txt for license information
// See https://swift.org/CONTRIBUTORS.txt for the list of Swift project authors
//
//===----------------------------------------------------------------------===//

#include "TestContext.h"
#include "swift/AST/AvailabilityContext.h"
#include "swift/AST/AvailabilityDomain.h"
#include "swift/AST/Module.h"
#include "swift/Strings.h"
#include "llvm/TargetParser/Triple.h"
#include "gtest/gtest.h"

using namespace swift;
using namespace swift::unittest;

static llvm::VersionTuple getPlatformIntro(const AvailabilityContext &context) {
  return context.getPlatformRange().getRawVersionRange().getLowerEndpoint();
}

static AvailabilityRange getAvailabilityRange(unsigned major, unsigned minor) {
  return AvailabilityRange(llvm::VersionTuple(major, minor));
}

class AvailabilityContextTest : public ::testing::Test {
public:
  const TestContext defaultTestContext{
      llvm::Triple("x86_64", "apple", "macosx10.9")};

  struct {
    const AvailabilityDomain universal = AvailabilityDomain::forUniversal();
    const AvailabilityDomain macOS =
        AvailabilityDomain::forPlatform(PlatformKind::macOS);
    const AvailabilityDomain macOSAppExt = AvailabilityDomain::forPlatform(
        PlatformKind::macOSApplicationExtension);
  } domains;
};

TEST_F(AvailabilityContextTest, PlatformRange) {
  auto &ctx = defaultTestContext.Ctx;

  auto macOS10_9 = AvailabilityContext::forDeploymentTarget(ctx);
  EXPECT_EQ(getPlatformIntro(macOS10_9), llvm::VersionTuple(10, 9));

  // Attempt to constrain the macOS version to >= 10.8. Since the context is
  // already >= 10.9, this should have no effect.
  auto macOS10_8 = macOS10_9;
  macOS10_8.constrainWithPlatformRange(getAvailabilityRange(10, 8), ctx);
  EXPECT_EQ(macOS10_8, macOS10_9);

  // Attempt to constrain the macOS version to >= 10.9. Since the context is
  // already >= 10.9, this should have no effect.
  auto stillMacOS10_9 = macOS10_9;
  stillMacOS10_9.constrainWithPlatformRange(getAvailabilityRange(10, 9), ctx);
  EXPECT_EQ(stillMacOS10_9, macOS10_9);

  // Constrain the macOS version to >= 10.10 instead. The resulting context
  // should be a new context that is less available than the deployment target
  // context (a.k.a. "contained by").
  auto macOS10_10 = macOS10_9;
  macOS10_10.constrainWithPlatformRange(getAvailabilityRange(10, 10), ctx);
  EXPECT_EQ(getPlatformIntro(macOS10_10), llvm::VersionTuple(10, 10));
  EXPECT_NE(macOS10_9, macOS10_10);
  EXPECT_TRUE(macOS10_10.isContainedIn(macOS10_9));
  EXPECT_FALSE(macOS10_9.isContainedIn(macOS10_10));
}

TEST_F(AvailabilityContextTest, UnavailableDomains) {
  auto &ctx = defaultTestContext.Ctx;

  auto macOS10_9 = AvailabilityContext::forDeploymentTarget(ctx);
  EXPECT_FALSE(macOS10_9.isUnavailable());
  EXPECT_FALSE(macOS10_9.isUnavailableForDomain(domains.macOS));
  EXPECT_FALSE(macOS10_9.isUnavailableForDomain(domains.macOSAppExt));
  EXPECT_FALSE(macOS10_9.isUnavailableForDomain(domains.universal));

  // Constrain the deployment target context by adding unavailability on macOS.
  // The resulting context should be a new context that is less available than
  // the deployment target context (a.k.a. "contained by").
  auto unavailableOnMacOS = macOS10_9;
  unavailableOnMacOS.constrainWithUnavailableDomain(domains.macOS, ctx);
  EXPECT_TRUE(unavailableOnMacOS.isUnavailable());
  EXPECT_TRUE(unavailableOnMacOS.isUnavailableForDomain(domains.macOS));
  EXPECT_TRUE(unavailableOnMacOS.isUnavailableForDomain(domains.macOSAppExt));
  EXPECT_FALSE(unavailableOnMacOS.isUnavailableForDomain(domains.universal));
  EXPECT_NE(unavailableOnMacOS, macOS10_9);
  EXPECT_TRUE(unavailableOnMacOS.isContainedIn(macOS10_9));
  EXPECT_FALSE(macOS10_9.isContainedIn(unavailableOnMacOS));

  // Constraining a context that is already unavailable on macOS by adding
  // unavailability on macOS should have no effect.
  auto stillUnavailableOnMacOS = unavailableOnMacOS;
  stillUnavailableOnMacOS.constrainWithUnavailableDomain(domains.macOS, ctx);
  EXPECT_EQ(unavailableOnMacOS, stillUnavailableOnMacOS);

  // Constraining unavailability on macOS application extensions should also
  // have no effect.
  auto unavailableInAppExt = unavailableOnMacOS;
  unavailableInAppExt.constrainWithUnavailableDomain(domains.macOSAppExt, ctx);
  EXPECT_EQ(unavailableOnMacOS, unavailableInAppExt);

  // FIXME: [availability] Test adding unavailability for an independent domain.

  // Constraining the context to be universally unavailable should create a
  // new context that contains the context that was unavailable on macOS only.
  auto unavailableUniversally = unavailableOnMacOS;
  unavailableUniversally.constrainWithUnavailableDomain(domains.universal, ctx);
  EXPECT_TRUE(unavailableUniversally.isUnavailable());
  EXPECT_TRUE(unavailableUniversally.isUnavailableForDomain(domains.macOS));
  EXPECT_TRUE(
      unavailableUniversally.isUnavailableForDomain(domains.macOSAppExt));
  EXPECT_TRUE(unavailableUniversally.isUnavailableForDomain(domains.universal));
  EXPECT_NE(unavailableUniversally, unavailableOnMacOS);
  EXPECT_TRUE(unavailableUniversally.isContainedIn(unavailableOnMacOS));
  EXPECT_TRUE(unavailableUniversally.isContainedIn(macOS10_9));
  EXPECT_FALSE(unavailableOnMacOS.isContainedIn(unavailableUniversally));
  EXPECT_FALSE(macOS10_9.isContainedIn(unavailableUniversally));
}

TEST_F(AvailabilityContextTest, VersionedCustomDomain) {
  auto &ctx = defaultTestContext.Ctx;
  auto *mod = ctx.getLoadedModule(ctx.getIdentifier(STDLIB_NAME));
  auto domain = AvailabilityDomain::forCustom(CustomAvailabilityDomain::get(
      "Versioned", CustomAvailabilityDomain::Kind::Dynamic, mod, nullptr,
      nullptr, ctx, /*versioned=*/true, "versioned_is_available"));

  auto macOS10_9 = AvailabilityContext::forDeploymentTarget(ctx);

  auto versioned2_0 = macOS10_9;
  versioned2_0.constrainWithAvailabilityRange(getAvailabilityRange(2, 0),
                                              domain, ctx);
  EXPECT_NE(versioned2_0, macOS10_9);
  EXPECT_TRUE(versioned2_0.isContainedIn(macOS10_9));
  EXPECT_FALSE(macOS10_9.isContainedIn(versioned2_0));

  // A context with a larger minimum version is contained in a context with a
  // smaller minimum version, but not the other way around.
  auto versioned3_0 = versioned2_0;
  versioned3_0.constrainWithAvailabilityRange(getAvailabilityRange(3, 0),
                                              domain, ctx);
  EXPECT_NE(versioned3_0, versioned2_0);
  EXPECT_TRUE(versioned3_0.isContainedIn(versioned2_0));
  EXPECT_FALSE(versioned2_0.isContainedIn(versioned3_0));
  EXPECT_TRUE(versioned3_0.isContainedIn(versioned3_0));

  // Constraining with a smaller minimum version should have no effect.
  auto stillVersioned3_0 = versioned3_0;
  stillVersioned3_0.constrainWithAvailabilityRange(getAvailabilityRange(1, 0),
                                                   domain, ctx);
  EXPECT_EQ(stillVersioned3_0, versioned3_0);

  // A context that is unavailable in the domain is contained in contexts that
  // are available in the domain, but not the other way around.
  auto unavailable = macOS10_9;
  unavailable.constrainWithUnavailableDomain(domain, ctx);
  EXPECT_TRUE(unavailable.isContainedIn(versioned2_0));
  EXPECT_FALSE(versioned2_0.isContainedIn(unavailable));
}
