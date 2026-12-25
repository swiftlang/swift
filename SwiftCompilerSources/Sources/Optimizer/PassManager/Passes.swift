//===--- Passes.swift ---- instruction and function passes ----------------===//
//
// This source file is part of the Swift.org open source project
//
// Copyright (c) 2014 - 2022 Apple Inc. and the Swift project authors
// Licensed under Apache License v2.0 with Runtime Library Exception
//
// See https://swift.org/LICENSE.txt for license information
// See https://swift.org/CONTRIBUTORS.txt for the list of Swift project authors
//
//===----------------------------------------------------------------------===//
import SIL
import OptimizerBridging

struct FunctionPass {

  let name: String
  let runFunction: (Function, FunctionPassContext) -> ()

  init(name: String, _ runFunction: @escaping (Function, FunctionPassContext) -> ()) {
    self.name = name
    self.runFunction = runFunction
  }

  func run(_ bridgedCtxt: BridgedFunctionPassCtxt) {
    let function = bridgedCtxt.function.function
    let context = FunctionPassContext(_bridged: bridgedCtxt.passContext)
    runFunction(function, context)
  }
}

struct ModulePass {

  let name: String
  let runFunction: (ModulePassContext) -> ()

  /// Whether the functions whose bodies get deserialized while the pass runs
  /// are recorded, so that the pass can get them from
  /// `ModulePassContext.popDeserializedFunction`.
  let recordsDeserializedFunctions: Bool

  init(name: String, recordsDeserializedFunctions: Bool = false,
       _ runFunction: @escaping (ModulePassContext) -> ()) {
    self.name = name
    self.recordsDeserializedFunctions = recordsDeserializedFunctions
    self.runFunction = runFunction
  }

  func run(_ bridgedCtxt: BridgedContext) {
    let context = ModulePassContext(_bridged: bridgedCtxt)
    runFunction(context)
  }
}
