//===- ParseTestSpecification.h - Parsing for test instructions -*- C++ -*-===//
//
// This source file is part of the Swift.org open source project
//
// Copyright (c) 2014 - 2023 Apple Inc. and the Swift project authors
// Licensed under Apache License v2.0 with Runtime Library Exception
//
// See https://swift.org/LICENSE.txt for license information
// See https://swift.org/CONTRIBUTORS.txt for the list of Swift project authors
//
//===----------------------------------------------------------------------===//
//
// This file defines test::FunctionTest.
//
//===----------------------------------------------------------------------===//

#include "swift/SIL/Test.h"
#include "llvm/Support/CommandLine.h"
#include "llvm/Support/raw_ostream.h"

using namespace llvm;
using namespace swift;
using namespace swift::test;

namespace {

class Registry {
  StringMap<FunctionTest> registeredTests;
  SwiftNativeFunctionTestThunk functionTestThunk;
  SwiftNativeFunctionTestThunk silTestThunk;

public:
  static Registry &get() {
    static Registry registry;
    return registry;
  }

  void registerFunctionTest(FunctionTest test, StringRef name) {
    auto inserted = registeredTests.insert({name, test}).second;
    assert(inserted);
    (void)inserted;
  }


  void registerFunctionTestThunk(SwiftNativeFunctionTestThunk thunk) {
    this->functionTestThunk = thunk;
  }

  void registerTestThunk(SwiftNativeFunctionTestThunk thunk) {
    this->silTestThunk = thunk;
  }

  SwiftNativeFunctionTestThunk getFunctionTestThunk() { return functionTestThunk; }
  SwiftNativeFunctionTestThunk getSILTestThunk() { return silTestThunk; }

  FunctionTest getFunctionTest(StringRef name) {
    auto iter = registeredTests.find(name);
    if (iter == registeredTests.end()) {
      llvm::errs() << "Found no test named " << name << "!\n";
      print(llvm::errs());
    }
    return iter->getValue();
  }

  void print(raw_ostream &OS) const {
    OS << "test::Registry(" << this << ") with " << registeredTests.size()
       << " entries: {{\n";
    for (auto &stringMapEntry : registeredTests) {
      OS << "\t" << stringMapEntry.getKey() << " -> "
         << &stringMapEntry.getValue() << "\n";
    }
    OS << "}} test::Registry(" << this << ")\n";
  }

  void dump() const { print(llvm::dbgs()); }
};

} // end anonymous namespace

void registerFunctionTestThunk(SwiftNativeFunctionTestThunk thunk) {
  Registry::get().registerFunctionTestThunk(thunk);
}

void registerTestThunk(SwiftNativeFunctionTestThunk thunk) {
  Registry::get().registerTestThunk(thunk);
}

// Used by the mutation-tester utility (utils/swift-dev-utils).
// The mutation tester instruments SwiftCompilerSources with conditional mutations,
// each identified by a positive integer. This option selects the active mutation.
// Zero (the default) means: no mutation is active.
static llvm::cl::opt<int> MutationTest(
    "mutation-test", llvm::cl::init(0),
    llvm::cl::desc("Enable mutation <N> in a compiler built with mutated sources"));

SwiftInt getMutationTestValue() {
  return MutationTest;
}

FunctionTest::FunctionTest(StringRef name, Invocation invocation)
    : invocation(invocation), pass(nullptr), function(nullptr),
      dependencies(nullptr) {
  Registry::get().registerFunctionTest(*this, name);
}
FunctionTest::FunctionTest(StringRef name, NativeSwiftInvocation invocation,
                           bool isSILTest)
    : invocation(invocation), isSwiftSILTest(isSILTest), pass(nullptr),
      function(nullptr), dependencies(nullptr) {}

void FunctionTest::createNativeSwiftFunctionTest(
    StringRef name, NativeSwiftInvocation invocation, bool isSILTest) {
  Registry::get().registerFunctionTest({name, invocation, isSILTest}, name);
}

FunctionTest FunctionTest::get(StringRef name) {
  return Registry::get().getFunctionTest(name);
}

void FunctionTest::run(SILFunction &function, Arguments &arguments,
                       SILFunctionTransform &pass, Dependencies &dependencies) {
  this->pass = &pass;
  this->function = &function;
  this->dependencies = &dependencies;
  if (invocation.isa<Invocation>()) {
    auto fn = invocation.get<Invocation>();
    fn(function, arguments, *this);
  } else {
    llvm::outs().flush();
    auto *fn = invocation.get<NativeSwiftInvocation>();
    auto thunk = isSwiftSILTest ? Registry::get().getSILTestThunk()
                                : Registry::get().getFunctionTestThunk();
    thunk(fn, {&function}, {&arguments}, {getSILContext()});
    fflush(stdout);
  }
  this->pass = nullptr;
  this->function = nullptr;
  this->dependencies = nullptr;
}

DominanceInfo *FunctionTest::getDominanceInfo() {
  return dependencies->getDominanceInfo();
}

DeadEndBlocks *FunctionTest::getDeadEndBlocks() {
  return dependencies->getDeadEndBlocks();
}

SILPassManager *FunctionTest::getPassManager() {
  return dependencies->getPassManager();
}

SILContext *FunctionTest::getSILContext() {
  return dependencies->getSILContext();
}
