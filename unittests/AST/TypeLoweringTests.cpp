//===--- TypeLoweringTests.cpp - SIL type property tests --------------------===//
//
// This source file is part of the Swift.org open source project
//
// Copyright (c) 2026 Apple Inc. and the Swift project authors
// Licensed under Apache License v2.0 with Runtime Library Exception
//
// See https://swift.org/LICENSE.txt for license information
// See https://swift.org/CONTRIBUTORS.txt for the list of Swift project authors
//
//===----------------------------------------------------------------------===//

#include "TestContext.h"
#include "swift/AST/AbstractLayout.h"
#include "swift/AST/Decl.h"
#include "swift/AST/SynthesizedDeclBuilder.h"
#include "swift/SIL/Projection.h"
#include "swift/SIL/SILModule.h"
#include "swift/SIL/TypeLowering.h"
#include "gtest/gtest.h"

using namespace swift;
using namespace swift::unittest;

TEST(TypeLowering, MissingStoredPropertyProperties) {
  SILTypeProperties cases[] = {
      SILTypeProperties::forTrivial(),
      SILTypeProperties::forRawPointer(),
      SILTypeProperties::forReference(),
      SILTypeProperties::forOpaque(),
  };
  cases[2].setHasPack();
  cases[3].setNonEscapable();
  cases[3].setCustomAssign();

  for (auto properties : cases) {
    TestContext C;
    auto *decl = C.makeNominal<StructDecl>("Wrapper");
    decl->setImplicit();
    AbstractTypeLayout layout;
    layout.typeProperties = properties;
    auto *missing = MissingMemberDecl::create(
        C.Ctx, decl, C.Ctx.getIdentifier("storage"), 0, true, &layout);
    decl->addMember(missing);

    Lowering::TypeConverter converter(*decl->getModuleContext());
    auto actual = converter.getTypeProperties(
        decl->getDeclaredInterfaceType(), TypeExpansionContext::minimal());
    EXPECT_EQ(actual.Flags, properties.Flags);
  }
}

TEST(TypeLowering, MissingStoredPropertiesRemainOpaque) {
  TestContext C;
  auto *decl = C.makeNominal<StructDecl>("Wrapper");
  decl->setImplicit();
  AbstractTypeLayout layout;
  layout.typeProperties = SILTypeProperties::forReference();
  auto *missing = MissingMemberDecl::create(
      C.Ctx, decl, C.Ctx.getIdentifier("storage"), 0, false, &layout);
  decl->addMember(missing);
  VarDecl *visible =
      VarDeclBuilder(decl, C.Ctx.getIdentifier("visible"))
          .type(C.Ctx.TheRawPointerType);
  decl->addMember(visible);

  Lowering::TypeConverter converter(*decl->getModuleContext());
  auto type = SILType::getPrimitiveObjectType(
      decl->getDeclaredInterfaceType()->getCanonicalType());
  auto context = TypeExpansionContext::minimal();
  auto &lowering = converter.getTypeLowering(type, context);
  EXPECT_FALSE(lowering.isTrivial());
  EXPECT_TRUE(type.aggregateHasUnreferenceableStorage());

  std::string dump;
  llvm::raw_string_ostream os(dump);
  lowering.printForAbstractTypeLayoutInfo(converter, os, 0);
  EXPECT_NE(dump.find("MiscNontrivialTypeLowering"), std::string::npos);
  EXPECT_EQ(dump.find("childTypeLowerings"), std::string::npos);

  auto module = SILModule::createEmptyModule(decl->getModuleContext(),
                                             converter, C.SILOpts);
  EXPECT_FALSE(type.getSingletonAggregateFieldType(
      *module, ResilienceExpansion::Maximal));
  SmallVector<Projection, 4> projections;
  Projection::getFirstLevelProjections(type, *module, context, projections);
  EXPECT_TRUE(projections.empty());
}
