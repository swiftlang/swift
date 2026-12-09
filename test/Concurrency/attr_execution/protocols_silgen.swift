// RUN: %target-swift-emit-silgen %s -module-name attr_execution_silgen -target %target-swift-5.1-abi-triple -DSWIFT_FIVE | %FileCheck -check-prefix CHECK -check-prefix FIVE %s
// RUN: %target-swift-emit-silgen %s -swift-version 6 -module-name attr_execution_silgen -target %target-swift-5.1-abi-triple | %FileCheck -check-prefix CHECK -check-prefix SIX %s

// We codegen slightly differently for swift 5 vs swift 6, so we need to check
// both.

// REQUIRES: asserts
// REQUIRES: concurrency

protocol P {
  nonisolated(nonsending) func callerTest() async
  @concurrent func concurrentTest() async
  @MainActor func mainActorTest() async
}

protocol Q {
  nonisolated(nonsending) var test: String { get async throws }
  nonisolated(nonsending) func fnTest() async
}

struct AllDefault : P {
  // CHECK-LABEL: sil private [transparent] [thunk] [ossa] @$s21attr_execution_silgen10AllDefaultVAA1PA2aDP10callerTestyyYaFTW : $@convention(witness_method: P) @caller_isolated @async (@sil_isolated @sil_implicit_leading_param @guaranteed Builtin.ImplicitActor, @in_guaranteed AllDefault) -> () {
  // CHECK: bb0([[ACTOR:%.*]] : @guaranteed $Builtin.ImplicitActor, [[SELF:%.*]] : $*AllDefault):
  // CHECK:   [[LOAD:%.*]] = load [trivial] [[SELF]]
  // CHECK:   [[FUNC:%.*]] = function_ref @$s21attr_execution_silgen10AllDefaultV10callerTestyyYaF : $@convention(method) @caller_isolated @async (@sil_isolated @sil_implicit_leading_param @guaranteed Builtin.ImplicitActor, AllDefault) -> ()
  // CHECK:   apply [[FUNC]]([[ACTOR]], [[LOAD]])
  // CHECK:   hop_to_executor [[ACTOR]]
  // CHECK: } // end sil function '$s21attr_execution_silgen10AllDefaultVAA1PA2aDP10callerTestyyYaFTW'
  func callerTest() async {}

  // CHECK-LABEL: sil private [transparent] [thunk] [ossa] @$s21attr_execution_silgen10AllDefaultVAA1PA2aDP14concurrentTestyyYaFTW : $@convention(witness_method: P) @async (@in_guaranteed AllDefault) -> () {
  // CHECK: bb0([[SELF:%.*]] : $*AllDefault):
  // CHECK:   [[LOAD:%.*]] = load [trivial] [[SELF]]
  // CHECK:   [[FUNC:%.*]] = function_ref @$s21attr_execution_silgen10AllDefaultV14concurrentTestyyYaF : $@convention(method) @async (AllDefault) -> ()
  // CHECK:   apply [[FUNC]]([[LOAD]])
  // CHECK: } // end sil function '$s21attr_execution_silgen10AllDefaultVAA1PA2aDP14concurrentTestyyYaFTW'
  func concurrentTest() async {}

  // CHECK-LABEL: sil private [transparent] [thunk] [ossa] @$s21attr_execution_silgen10AllDefaultVAA1PA2aDP13mainActorTestyyYaFTW : $@convention(witness_method: P) @async (@in_guaranteed AllDefault) -> () {
  // CHECK: bb0([[SELF:%.*]] : $*AllDefault):
  // CHECK:   [[LOAD:%.*]] = load [trivial] [[SELF]]
  // CHECK:   [[FUNC:%.*]] = function_ref @$s21attr_execution_silgen10AllDefaultV13mainActorTestyyYaF : $@convention(method) @async (AllDefault) -> ()
  // CHECK:   apply [[FUNC]]([[LOAD]])
  // CHECK: } // end sil function '$s21attr_execution_silgen10AllDefaultVAA1PA2aDP13mainActorTestyyYaFTW'
  func mainActorTest() async {}
}

struct AllCaller : P {
  // CHECK-LABEL: sil private [transparent] [thunk] [ossa] @$s21attr_execution_silgen9AllCallerVAA1PA2aDP10callerTestyyYaFTW : $@convention(witness_method: P) @caller_isolated @async (@sil_isolated @sil_implicit_leading_param @guaranteed Builtin.ImplicitActor, @in_guaranteed AllCaller) -> () {
  // CHECK: bb0([[ACTOR:%.*]] : @guaranteed $Builtin.ImplicitActor, [[SELF:%.*]] : $*AllCaller):
  // CHECK:   [[LOAD:%.*]] = load [trivial] [[SELF]]
  // CHECK:   [[FUNC:%.*]] = function_ref @$s21attr_execution_silgen9AllCallerV10callerTestyyYaF : $@convention(method) @caller_isolated @async (@sil_isolated @sil_implicit_leading_param @guaranteed Builtin.ImplicitActor, AllCaller) -> ()
  // CHECK:   apply [[FUNC]]([[ACTOR]], [[LOAD]])
  // CHECK:   hop_to_executor [[ACTOR]]
  // CHECK: } // end sil function '$s21attr_execution_silgen9AllCallerVAA1PA2aDP10callerTestyyYaFTW'
  nonisolated(nonsending) func callerTest() async {}

  // CHECK-LABEL: sil private [transparent] [thunk] [ossa] @$s21attr_execution_silgen9AllCallerVAA1PA2aDP14concurrentTestyyYaFTW : $@convention(witness_method: P) @async (@in_guaranteed AllCaller) -> () {
  // CHECK: bb0([[SELF:%.*]] : $*AllCaller):
  // CHECK:   [[LOAD:%.*]] = load [trivial] [[SELF]]
  // CHECK:   [[FUNC:%.*]] = function_ref @$s21attr_execution_silgen9AllCallerV14concurrentTestyyYaF : $@convention(method) @caller_isolated @async (@sil_isolated @sil_implicit_leading_param @guaranteed Builtin.ImplicitActor, AllCaller) -> ()
  // CHECK:   [[NIL:%.*]] = enum $Optional<any Actor>, #Optional.none!enumelt
  // CHECK:   [[NIL_CAST:%.*]] = unchecked_value_cast [[NIL]] to $Builtin.ImplicitActor
  // CHECK:   hop_to_executor [[NIL_CAST]]
  // CHECK:   apply [[FUNC]]([[NIL_CAST]], [[LOAD]])
  // CHECK: } // end sil function '$s21attr_execution_silgen9AllCallerVAA1PA2aDP14concurrentTestyyYaFTW'
  nonisolated(nonsending) func concurrentTest() async {}

  // CHECK-LABEL: sil private [transparent] [thunk] [ossa] @$s21attr_execution_silgen9AllCallerVAA1PA2aDP13mainActorTestyyYaFTW : $@convention(witness_method: P) @async (@in_guaranteed AllCaller) -> () {
  // CHECK: bb0([[SELF:%.*]] : $*AllCaller):
  // CHECK:   [[LOAD:%.*]] = load [trivial] [[SELF]]
  // CHECK:   [[FUNC:%.*]] = function_ref @$s21attr_execution_silgen9AllCallerV13mainActorTestyyYaF : $@convention(method) @caller_isolated @async (@sil_isolated @sil_implicit_leading_param @guaranteed Builtin.ImplicitActor, AllCaller) -> ()
  // CHECK:   [[MAIN_ACTOR:%.*]] = apply {{%.*}}({{%.*}}) : $@convention(method) (@thick MainActor.Type) -> @owned MainActor
  // CHECK:   [[EXIS_MAIN_ACTOR:%.*]] = init_existential_ref [[MAIN_ACTOR]]
  // CHECK:   [[OPT_MAIN_ACTOR:%.*]] = enum $Optional<any Actor>, #Optional.some!enumelt, [[EXIS_MAIN_ACTOR]]
  // CHECK:   [[OPT_MAIN_ACTOR_B:%.*]] = begin_borrow [[OPT_MAIN_ACTOR]]
  // CHECK:   [[OPT_MAIN_ACTOR_B_CAST:%.*]] = unchecked_value_cast [[OPT_MAIN_ACTOR_B]] to $Builtin.ImplicitActor
  // CHECK:   hop_to_executor [[OPT_MAIN_ACTOR_B_CAST]]
  // CHECK:   apply [[FUNC]]([[OPT_MAIN_ACTOR_B_CAST]], [[LOAD]])
  // CHECK: } // end sil function '$s21attr_execution_silgen9AllCallerVAA1PA2aDP13mainActorTestyyYaFTW'
  nonisolated(nonsending) func mainActorTest() async {}
}

struct AllConcurrent : P {
  // CHECK-LABEL: sil private [transparent] [thunk] [ossa] @$s21attr_execution_silgen13AllConcurrentVAA1PA2aDP10callerTestyyYaFTW : $@convention(witness_method: P) @caller_isolated @async (@sil_isolated @sil_implicit_leading_param @guaranteed Builtin.ImplicitActor, @in_guaranteed AllConcurrent) -> () {
  // CHECK: bb0([[ACTOR]] : @guaranteed $Builtin.ImplicitActor, [[SELF:%.*]] :
  // CHECK:   [[LOAD:%.*]] = load [trivial] [[SELF]]
  // CHECK:   [[FUNC:%.*]] = function_ref @$s21attr_execution_silgen13AllConcurrentV10callerTestyyYaF : $@convention(method) @async (AllConcurrent) -> ()
  // CHECK:   apply [[FUNC]]([[LOAD]])
  // CHECK:   hop_to_executor [[ACTOR]]
  // CHECK: } // end sil function '$s21attr_execution_silgen13AllConcurrentVAA1PA2aDP10callerTestyyYaFTW'
  @concurrent func callerTest() async {}

  // CHECK-LABEL: sil private [transparent] [thunk] [ossa] @$s21attr_execution_silgen13AllConcurrentVAA1PA2aDP14concurrentTestyyYaFTW : $@convention(witness_method: P) @async (@in_guaranteed AllConcurrent) -> () {
  // CHECK: bb0([[SELF:%.*]] :  
  // CHECK:   [[LOAD:%.*]] = load [trivial] [[SELF]]
  // CHECK:   [[FUNC:%.*]] = function_ref @$s21attr_execution_silgen13AllConcurrentV14concurrentTestyyYaF : $@convention(method) @async (AllConcurrent) -> ()
  // CHECK:   apply [[FUNC]]([[LOAD]])
  // CHECK: } // end sil function '$s21attr_execution_silgen13AllConcurrentVAA1PA2aDP14concurrentTestyyYaFTW'
  @concurrent func concurrentTest() async {}

  // CHECK-LABEL: sil private [transparent] [thunk] [ossa] @$s21attr_execution_silgen13AllConcurrentVAA1PA2aDP13mainActorTestyyYaFTW : $@convention(witness_method: P) @async (@in_guaranteed AllConcurrent) -> () {
  // CHECK: bb0([[SELF:%.*]] :
  // CHECK:   [[LOAD:%.*]] = load [trivial] [[SELF]]
  // CHECK:   [[FUNC:%.*]] = function_ref @$s21attr_execution_silgen13AllConcurrentV13mainActorTestyyYaF : $@convention(method) @async (AllConcurrent) -> ()
  // CHECK:   apply [[FUNC]]([[LOAD]])
  // CHECK: } // end sil function '$s21attr_execution_silgen13AllConcurrentVAA1PA2aDP13mainActorTestyyYaFTW'
  @concurrent func mainActorTest() async {}
}

struct AllMainActor : P {
  // CHECK-LABEL: sil private [transparent] [thunk] [ossa] @$s21attr_execution_silgen12AllMainActorVAA1PA2aDP10callerTestyyYaFTW : $@convention(witness_method: P) @caller_isolated @async (@sil_isolated @sil_implicit_leading_param @guaranteed Builtin.ImplicitActor, @in_guaranteed AllMainActor) -> () {
  // CHECK: bb0([[ACTOR:%.*]] : @guaranteed $Builtin.ImplicitActor, [[SELF:%.*]] :
  // CHECK:   [[LOAD:%.*]] = load [trivial] [[SELF]]
  // CHECK:   [[FUNC:%.*]] = function_ref @$s21attr_execution_silgen12AllMainActorV10callerTestyyYaF : $@convention(method) @async (AllMainActor) -> ()
  // CHECK:   apply [[FUNC]]([[LOAD]])
  // CHECK:   hop_to_executor [[ACTOR]]
  // CHECK: } // end sil function '$s21attr_execution_silgen12AllMainActorVAA1PA2aDP10callerTestyyYaFTW'
  @MainActor func callerTest() async {}

  // CHECK-LABEL: sil private [transparent] [thunk] [ossa] @$s21attr_execution_silgen12AllMainActorVAA1PA2aDP14concurrentTestyyYaFTW : $@convention(witness_method: P) @async (@in_guaranteed AllMainActor) -> () {
  // CHECK: bb0([[SELF:%.*]] :
  // CHECK:   [[LOAD:%.*]] = load [trivial] [[SELF]]
  // CHECK:   [[FUNC:%.*]] = function_ref @$s21attr_execution_silgen12AllMainActorV14concurrentTestyyYaF : $@convention(method) @async (AllMainActor) -> ()
  // CHECK:   apply [[FUNC]]([[LOAD]])
  // CHECK: } // end sil function '$s21attr_execution_silgen12AllMainActorVAA1PA2aDP14concurrentTestyyYaFTW'
  @MainActor func concurrentTest() async {}

  // CHECK-LABEL: sil private [transparent] [thunk] [ossa] @$s21attr_execution_silgen12AllMainActorVAA1PA2aDP04mainF4TestyyYaFTW : $@convention(witness_method: P) @async (@in_guaranteed AllMainActor) -> () {
  // CHECK: bb0([[SELF:%.*]] :
  // CHECK:   [[LOAD:%.*]] = load [trivial] [[SELF]]
  // CHECK:   [[FUNC:%.*]] = function_ref @$s21attr_execution_silgen12AllMainActorV04mainF4TestyyYaF : $@convention(method) @async (AllMainActor) -> ()
  // CHECK:   apply [[FUNC]]([[LOAD]])
  // CHECK: } // end sil function '$s21attr_execution_silgen12AllMainActorVAA1PA2aDP04mainF4TestyyYaFTW'
  @MainActor func mainActorTest() async {}
}

// Make sure that stored/non-async witness doesn't inherit `nonisolated(nonsending)` but thunk dismatches correctly

struct TestWitnessWithStorage: Q {
  // CHECK-LABEL: sil hidden [transparent] [ossa] @$s21attr_execution_silgen22TestWitnessWithStorageV4testSSvg : $@convention(method) (@guaranteed TestWitnessWithStorage) -> @owned String
  // CHECK-LABEL: sil hidden [transparent] [ossa] @$s21attr_execution_silgen22TestWitnessWithStorageV4testSSvs : $@convention(method) (@owned String, @inout TestWitnessWithStorage) -> ()
  var test: String

  // CHECK-LABEL: sil hidden [ossa] @$s21attr_execution_silgen22TestWitnessWithStorageV02fnD0yyF : $@convention(method) (@guaranteed TestWitnessWithStorage) -> ()
  func fnTest() {}

  // CHECK-LABEL: sil private [transparent] [thunk] [ossa] @$s21attr_execution_silgen22TestWitnessWithStorageVAA1QA2aDP4testSSvgTW : $@convention(witness_method: Q) @caller_isolated @async (@sil_isolated @sil_implicit_leading_param @guaranteed Builtin.ImplicitActor, @in_guaranteed TestWitnessWithStorage) -> (@owned String, @error any Error)
  // CHECK: bb0([[ISOLATION:%.*]] : @guaranteed $Builtin.ImplicitActor, [[SELF:%.*]] : $*TestWitnessWithStorage):
  // CHECK-NEXT: [[BORROWED_SELF:%.*]] = load_borrow [[SELF]]
  // CHECK: [[WITNESS:%.*]] = function_ref @$s21attr_execution_silgen22TestWitnessWithStorageV4testSSvg : $@convention(method) (@guaranteed TestWitnessWithStorage) -> @owned String
  // CHECK-NEXT: [[RESULT:%.*]] = apply [[WITNESS]]([[BORROWED_SELF]]) : $@convention(method) (@guaranteed TestWitnessWithStorage) -> @owned String
  // CHECK-NEXT: hop_to_executor [[ISOLATION]]
  // CHECK-NEXT: end_borrow [[BORROWED_SELF]]
  // CHECK-NEXT: return [[RESULT]]
  // CHECK-NEXT: } // end sil function '$s21attr_execution_silgen22TestWitnessWithStorageVAA1QA2aDP4testSSvgTW'

  // CHECK: sil private [transparent] [thunk] [ossa] @$s21attr_execution_silgen22TestWitnessWithStorageVAA1QA2aDP02fnD0yyYaFTW : $@convention(witness_method: Q) @caller_isolated @async (@sil_isolated @sil_implicit_leading_param @guaranteed Builtin.ImplicitActor, @in_guaranteed TestWitnessWithStorage) -> ()
  // CHECK: bb0([[ISOLATION:%.*]] : @guaranteed $Builtin.ImplicitActor, [[SELF:%.*]] : $*TestWitnessWithStorage):
  // CHECK-NEXT: [[BORROWED_SELF]] = load_borrow [[SELF]]
  // CHECK: [[WITNESS:%.*]] = function_ref @$s21attr_execution_silgen22TestWitnessWithStorageV02fnD0yyF : $@convention(method) (@guaranteed TestWitnessWithStorage) -> ()
  // CHECK-NEXT: {{.*}} = apply [[WITNESS]]([[BORROWED_SELF]]) : $@convention(method) (@guaranteed TestWitnessWithStorage) -> ()
  // CHECK-NEXT: [[RESULT:%.*]] = tuple ()
  // CHECK-NEXT: hop_to_executor [[ISOLATION]]
  // CHECK-NEXT: end_borrow [[BORROWED_SELF]]
  // CHECK-NEXT: return [[RESULT]]
  // CHECK-NEXT: } // end sil function '$s21attr_execution_silgen22TestWitnessWithStorageVAA1QA2aDP02fnD0yyYaFTW'
}

struct TestSyncWitness: Q {
  // CHECK-LABEL: sil hidden [ossa] @$s21attr_execution_silgen15TestSyncWitnessV4testSSvg : $@convention(method) (TestSyncWitness) -> @owned String
  var test: String { "" }

  // CHECK-LABEL: sil private [transparent] [thunk] [ossa] @$s21attr_execution_silgen15TestSyncWitnessVAA1QA2aDP4testSSvgTW : $@convention(witness_method: Q) @caller_isolated @async (@sil_isolated @sil_implicit_leading_param @guaranteed Builtin.ImplicitActor, @in_guaranteed TestSyncWitness) -> (@owned String, @error any Error)
  // CHECK: bb0([[ISOLATION:%.*]] : @guaranteed $Builtin.ImplicitActor, [[SELF:%.*]] : $*TestSyncWitness):
  // CHECK-NEXT: [[BORROWED_SELF:%.*]] = load [trivial] [[SELF]]
  // CHECK: [[WITNESS:%.*]] = function_ref @$s21attr_execution_silgen15TestSyncWitnessV4testSSvg : $@convention(method) (TestSyncWitness) -> @owned String
  // CHECK-NEXT: [[RESULT:%.*]] = apply [[WITNESS]]([[BORROWED_SELF]]) : $@convention(method) (TestSyncWitness) -> @owned String
  // CHECK-NEXT: hop_to_executor [[ISOLATION]]
  // CHECK-NEXT: return [[RESULT]]
  // CHECK-NEXT: } // end sil function '$s21attr_execution_silgen15TestSyncWitnessVAA1QA2aDP4testSSvgTW'

  // Tested in the `TestWitnessWithStorage`
  func fnTest() {}
}

// A nonisolated(nonsending) witness to a requirement isolated to an actor
// instance has to be given that actor as its isolation (rdar://193168161).

actor SomeActor {}

protocol ActorP: Actor {
  func selfIsolated() async
  var selfIsolatedProp: Int { get async }
}

actor ActorWitness: ActorP {
  // CHECK-LABEL: sil private [transparent] [thunk] [ossa] @$s21attr_execution_silgen12ActorWitnessCAA0D1PA2aDP12selfIsolatedyyYaFTW : $@convention(witness_method: ActorP) @async (@sil_isolated @guaranteed ActorWitness) -> () {
  // CHECK: bb0([[SELF:%.*]] : @guaranteed $ActorWitness):
  // CHECK:   [[SELF_COPY:%.*]] = copy_value [[SELF]]
  // CHECK:   [[ERASED:%.*]] = init_existential_ref [[SELF_COPY]] : $ActorWitness : $ActorWitness, $any Actor
  // CHECK:   [[OPT:%.*]] = enum $Optional<any Actor>, #Optional.some!enumelt, [[ERASED]]
  // CHECK:   [[OPT_B:%.*]] = begin_borrow [[OPT]]
  // CHECK:   [[ISOLATION:%.*]] = unchecked_value_cast [[OPT_B]] to $Builtin.ImplicitActor
  // CHECK:   hop_to_executor [[ISOLATION]]
  // CHECK:   apply {{%.*}}([[ISOLATION]], [[SELF]]) : $@convention(method) @caller_isolated @async (@sil_isolated @sil_implicit_leading_param @guaranteed Builtin.ImplicitActor, @guaranteed ActorWitness) -> ()
  // CHECK: } // end sil function '$s21attr_execution_silgen12ActorWitnessCAA0D1PA2aDP12selfIsolatedyyYaFTW'
  nonisolated(nonsending) func selfIsolated() async {}

  // CHECK-LABEL: sil private [transparent] [thunk] [ossa] @$s21attr_execution_silgen12ActorWitnessCAA0D1PA2aDP16selfIsolatedPropSivgTW : $@convention(witness_method: ActorP) @async (@sil_isolated @guaranteed ActorWitness) -> Int {
  // CHECK: bb0([[SELF:%.*]] : @guaranteed $ActorWitness):
  // CHECK:   [[SELF_COPY:%.*]] = copy_value [[SELF]]
  // CHECK:   [[ERASED:%.*]] = init_existential_ref [[SELF_COPY]] : $ActorWitness : $ActorWitness, $any Actor
  // CHECK:   [[OPT:%.*]] = enum $Optional<any Actor>, #Optional.some!enumelt, [[ERASED]]
  // CHECK:   [[OPT_B:%.*]] = begin_borrow [[OPT]]
  // CHECK:   [[ISOLATION:%.*]] = unchecked_value_cast [[OPT_B]] to $Builtin.ImplicitActor
  // CHECK:   hop_to_executor [[ISOLATION]]
  // CHECK:   apply {{%.*}}([[ISOLATION]], [[SELF]]) : $@convention(method) @caller_isolated @async (@sil_isolated @sil_implicit_leading_param @guaranteed Builtin.ImplicitActor, @guaranteed ActorWitness) -> Int
  // CHECK: } // end sil function '$s21attr_execution_silgen12ActorWitnessCAA0D1PA2aDP16selfIsolatedPropSivgTW'
  nonisolated(nonsending) var selfIsolatedProp: Int { get async { 0 } }
}

protocol ActorExtP: Actor {
  func fromExtension() async
}

extension ActorExtP {
  nonisolated(nonsending) func fromExtension() async {}
}

// CHECK-LABEL: sil private [transparent] [thunk] [ossa] @$s21attr_execution_silgen15ActorExtWitnessCAA0dE1PA2aDP13fromExtensionyyYaFTW : $@convention(witness_method: ActorExtP) @async (@sil_isolated @guaranteed ActorExtWitness) -> () {
// CHECK: bb0([[SELF:%.*]] : @guaranteed $ActorExtWitness):
// CHECK:   [[SELF_COPY:%.*]] = copy_value [[SELF]]
// CHECK:   [[ERASED:%.*]] = init_existential_ref [[SELF_COPY]] : $ActorExtWitness : $ActorExtWitness, $any Actor
// CHECK:   [[OPT:%.*]] = enum $Optional<any Actor>, #Optional.some!enumelt, [[ERASED]]
// CHECK:   [[OPT_B:%.*]] = begin_borrow [[OPT]]
// CHECK:   [[ISOLATION:%.*]] = unchecked_value_cast [[OPT_B]] to $Builtin.ImplicitActor
// CHECK:   hop_to_executor [[ISOLATION]]
// CHECK:   apply {{%.*}}<ActorExtWitness>([[ISOLATION]], [[SELF]])
// CHECK: } // end sil function '$s21attr_execution_silgen15ActorExtWitnessCAA0dE1PA2aDP13fromExtensionyyYaFTW'
actor ActorExtWitness: ActorExtP {}

protocol IsolatedParamP {
  func isolatedParam(_ a: isolated SomeActor) async
  func consumingIsolatedParam(_ a: consuming isolated SomeActor) async
  func optionalIsolatedParam(_ a: isolated SomeActor?) async
  func existentialIsolatedParam(_ a: isolated any Actor) async
  func opaqueIsolatedParam(_ a: isolated (any Actor)?) async
  func genericIsolatedParam<A: Actor>(_ a: isolated A) async
}

struct IsolatedParamWitness: IsolatedParamP {
  // CHECK-LABEL: sil private [transparent] [thunk] [ossa] @$s21attr_execution_silgen20IsolatedParamWitnessVAA0dE1PA2aDP08isolatedE0yyAA9SomeActorCYiYaFTW : $@convention(witness_method: IsolatedParamP) @async (@sil_isolated @guaranteed SomeActor, @in_guaranteed IsolatedParamWitness) -> () {
  // CHECK: bb0([[ACTOR:%.*]] : @guaranteed $SomeActor, [[SELF:%.*]] : $*IsolatedParamWitness):
  // CHECK:   [[ACTOR_COPY:%.*]] = copy_value [[ACTOR]]
  // CHECK:   [[ERASED:%.*]] = init_existential_ref [[ACTOR_COPY]] : $SomeActor : $SomeActor, $any Actor
  // CHECK:   [[OPT:%.*]] = enum $Optional<any Actor>, #Optional.some!enumelt, [[ERASED]]
  // CHECK:   [[OPT_B:%.*]] = begin_borrow [[OPT]]
  // CHECK:   [[ISOLATION:%.*]] = unchecked_value_cast [[OPT_B]] to $Builtin.ImplicitActor
  // CHECK:   hop_to_executor [[ISOLATION]]
  // CHECK:   apply {{%.*}}([[ISOLATION]], [[ACTOR]], {{%.*}}) : $@convention(method) @caller_isolated @async (@sil_isolated @sil_implicit_leading_param @guaranteed Builtin.ImplicitActor, @guaranteed SomeActor, IsolatedParamWitness) -> ()
  // CHECK: } // end sil function '$s21attr_execution_silgen20IsolatedParamWitnessVAA0dE1PA2aDP08isolatedE0yyAA9SomeActorCYiYaFTW'
  nonisolated(nonsending) func isolatedParam(_ a: SomeActor) async {}

  // The witness consumes the actor, so its isolation has to be a copy.
  //
  // CHECK-LABEL: sil private [transparent] [thunk] [ossa] @$s21attr_execution_silgen20IsolatedParamWitnessVAA0dE1PA2aDP09consumingdE0yyAA9SomeActorCnYiYaFTW : $@convention(witness_method: IsolatedParamP) @async (@sil_isolated @owned SomeActor, @in_guaranteed IsolatedParamWitness) -> () {
  // CHECK: bb0([[ACTOR:%.*]] : @owned $SomeActor, [[SELF:%.*]] : $*IsolatedParamWitness):
  // CHECK:   [[ACTOR_COPY:%.*]] = copy_value [[ACTOR]]
  // CHECK:   [[ERASED:%.*]] = init_existential_ref [[ACTOR_COPY]] : $SomeActor : $SomeActor, $any Actor
  // CHECK:   [[OPT:%.*]] = enum $Optional<any Actor>, #Optional.some!enumelt, [[ERASED]]
  // CHECK:   [[OPT_B:%.*]] = begin_borrow [[OPT]]
  // CHECK:   [[ISOLATION:%.*]] = unchecked_value_cast [[OPT_B]] to $Builtin.ImplicitActor
  // CHECK:   hop_to_executor [[ISOLATION]]
  // CHECK:   apply {{%.*}}([[ISOLATION]], [[ACTOR]], {{%.*}}) : $@convention(method) @caller_isolated @async (@sil_isolated @sil_implicit_leading_param @guaranteed Builtin.ImplicitActor, @owned SomeActor, IsolatedParamWitness) -> ()
  // CHECK: } // end sil function '$s21attr_execution_silgen20IsolatedParamWitnessVAA0dE1PA2aDP09consumingdE0yyAA9SomeActorCnYiYaFTW'
  nonisolated(nonsending) func consumingIsolatedParam(_ a: consuming SomeActor) async {}

  // CHECK-LABEL: sil private [transparent] [thunk] [ossa] @$s21attr_execution_silgen20IsolatedParamWitnessVAA0dE1PA2aDP08optionaldE0yyAA9SomeActorCSgYiYaFTW : $@convention(witness_method: IsolatedParamP) @async (@sil_isolated @guaranteed Optional<SomeActor>, @in_guaranteed IsolatedParamWitness) -> () {
  // CHECK: bb0([[ACTOR:%.*]] : @guaranteed $Optional<SomeActor>, [[SELF:%.*]] : $*IsolatedParamWitness):
  // CHECK:   [[ACTOR_COPY:%.*]] = copy_value [[ACTOR]]
  // CHECK:   switch_enum [[ACTOR_COPY]], case #Optional.some!enumelt: [[SOME_BB:bb[0-9]+]], case #Optional.none!enumelt: [[NONE_BB:bb[0-9]+]]
  // CHECK: [[SOME_BB]]([[PAYLOAD:%.*]] : @owned $SomeActor):
  // CHECK:   [[ERASED:%.*]] = init_existential_ref [[PAYLOAD]] : $SomeActor : $SomeActor, $any Actor
  // CHECK:   [[OPT:%.*]] = enum $Optional<any Actor>, #Optional.some!enumelt, [[ERASED]]
  // CHECK:   br [[CONT_BB:bb[0-9]+]]([[OPT]])
  // CHECK: [[NONE_BB]]:
  // CHECK:   [[NIL:%.*]] = enum $Optional<any Actor>, #Optional.none!enumelt
  // CHECK:   br [[CONT_BB]]([[NIL]])
  // CHECK: [[CONT_BB]]([[RESULT:%.*]] : @owned $Optional<any Actor>):
  // CHECK:   [[RESULT_B:%.*]] = begin_borrow [[RESULT]]
  // CHECK:   [[ISOLATION:%.*]] = unchecked_value_cast [[RESULT_B]] to $Builtin.ImplicitActor
  // CHECK:   hop_to_executor [[ISOLATION]]
  // CHECK:   apply {{%.*}}([[ISOLATION]], [[ACTOR]], {{%.*}}) : $@convention(method) @caller_isolated @async (@sil_isolated @sil_implicit_leading_param @guaranteed Builtin.ImplicitActor, @guaranteed Optional<SomeActor>, IsolatedParamWitness) -> ()
  // CHECK: } // end sil function '$s21attr_execution_silgen20IsolatedParamWitnessVAA0dE1PA2aDP08optionaldE0yyAA9SomeActorCSgYiYaFTW'
  nonisolated(nonsending) func optionalIsolatedParam(_ a: SomeActor?) async {}

  // CHECK-LABEL: sil private [transparent] [thunk] [ossa] @$s21attr_execution_silgen20IsolatedParamWitnessVAA0dE1PA2aDP011existentialdE0yyScA_pYiYaFTW : $@convention(witness_method: IsolatedParamP) @async (@sil_isolated @guaranteed any Actor, @in_guaranteed IsolatedParamWitness) -> () {
  // CHECK: bb0([[ACTOR:%.*]] : @guaranteed $any Actor, [[SELF:%.*]] : $*IsolatedParamWitness):
  // CHECK:   [[ACTOR_COPY:%.*]] = copy_value [[ACTOR]]
  // CHECK:   [[OPT:%.*]] = enum $Optional<any Actor>, #Optional.some!enumelt, [[ACTOR_COPY]]
  // CHECK:   [[OPT_B:%.*]] = begin_borrow [[OPT]]
  // CHECK:   [[ISOLATION:%.*]] = unchecked_value_cast [[OPT_B]] to $Builtin.ImplicitActor
  // CHECK:   hop_to_executor [[ISOLATION]]
  // CHECK:   apply {{%.*}}([[ISOLATION]], [[ACTOR]], {{%.*}}) : $@convention(method) @caller_isolated @async (@sil_isolated @sil_implicit_leading_param @guaranteed Builtin.ImplicitActor, @guaranteed any Actor, IsolatedParamWitness) -> ()
  // CHECK: } // end sil function '$s21attr_execution_silgen20IsolatedParamWitnessVAA0dE1PA2aDP011existentialdE0yyScA_pYiYaFTW'
  nonisolated(nonsending) func existentialIsolatedParam(_ a: any Actor) async {}

  // CHECK-LABEL: sil private [transparent] [thunk] [ossa] @$s21attr_execution_silgen20IsolatedParamWitnessVAA0dE1PA2aDP06opaquedE0yyScA_pSgYiYaFTW : $@convention(witness_method: IsolatedParamP) @async (@sil_isolated @guaranteed Optional<any Actor>, @in_guaranteed IsolatedParamWitness) -> () {
  // CHECK: bb0([[ACTOR:%.*]] : @guaranteed $Optional<any Actor>, [[SELF:%.*]] : $*IsolatedParamWitness):
  // CHECK:   [[ACTOR_COPY:%.*]] = copy_value [[ACTOR]]
  // CHECK:   [[ACTOR_COPY_B:%.*]] = begin_borrow [[ACTOR_COPY]]
  // CHECK:   [[ISOLATION:%.*]] = unchecked_value_cast [[ACTOR_COPY_B]] to $Builtin.ImplicitActor
  // CHECK:   hop_to_executor [[ISOLATION]]
  // CHECK:   apply {{%.*}}([[ISOLATION]], [[ACTOR]], {{%.*}}) : $@convention(method) @caller_isolated @async (@sil_isolated @sil_implicit_leading_param @guaranteed Builtin.ImplicitActor, @guaranteed Optional<any Actor>, IsolatedParamWitness) -> ()
  // CHECK: } // end sil function '$s21attr_execution_silgen20IsolatedParamWitnessVAA0dE1PA2aDP06opaquedE0yyScA_pSgYiYaFTW'
  nonisolated(nonsending) func opaqueIsolatedParam(_ a: (any Actor)?) async {}

  // CHECK-LABEL: sil private [transparent] [thunk] [ossa] @$s21attr_execution_silgen20IsolatedParamWitnessVAA0dE1PA2aDP07genericdE0yyqd__YiYaScARd__lFTW : $@convention(witness_method: IsolatedParamP) @async <τ_0_0 where τ_0_0 : Actor> (@sil_isolated @guaranteed τ_0_0, @in_guaranteed IsolatedParamWitness) -> () {
  // CHECK: bb0([[ACTOR:%.*]] : @guaranteed $τ_0_0, [[SELF:%.*]] : $*IsolatedParamWitness):
  // CHECK:   [[ACTOR_COPY:%.*]] = copy_value [[ACTOR]]
  // CHECK:   [[ERASED:%.*]] = init_existential_ref [[ACTOR_COPY]] : $τ_0_0 : $τ_0_0, $any Actor
  // CHECK:   [[OPT:%.*]] = enum $Optional<any Actor>, #Optional.some!enumelt, [[ERASED]]
  // CHECK:   [[OPT_B:%.*]] = begin_borrow [[OPT]]
  // CHECK:   [[ISOLATION:%.*]] = unchecked_value_cast [[OPT_B]] to $Builtin.ImplicitActor
  // CHECK:   hop_to_executor [[ISOLATION]]
  // CHECK:   apply {{%.*}}<τ_0_0>([[ISOLATION]], [[ACTOR]], {{%.*}})
  // CHECK: } // end sil function '$s21attr_execution_silgen20IsolatedParamWitnessVAA0dE1PA2aDP07genericdE0yyqd__YiYaScARd__lFTW'
  nonisolated(nonsending) func genericIsolatedParam<A: Actor>(_ a: A) async {}
}
