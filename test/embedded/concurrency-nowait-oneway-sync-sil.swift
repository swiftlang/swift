// RUN: %empty-directory(%t)
// RUN: %target-swift-frontend -emit-sil -enable-experimental-feature Embedded -enable-experimental-feature OnewayCalls -parse-as-library -wmo -module-name main %s -o %t/out.sil
// RUN: %FileCheck %s --check-prefix=PLAIN < %t/out.sil
// RUN: %FileCheck %s --check-prefix=CLOSURE < %t/out.sil
// RUN: %FileCheck %s --check-prefix=GLOBAL < %t/out.sil
// RUN: %target-swift-frontend -emit-ir -enable-experimental-feature Embedded -enable-experimental-feature OnewayCalls -parse-as-library -wmo -module-name main %s -o %t/out.ll
// RUN: %FileCheck %s --check-prefix=IR < %t/out.ll
// RUN: %FileCheck %s --check-prefix=NOFUNCLET < %t/out.ll

// REQUIRES: optimized_stdlib
// REQUIRES: concurrency
// REQUIRES: OS=macosx || OS=wasip1
// REQUIRES: swift_feature_Embedded
// REQUIRES: swift_feature_OnewayCalls

// In Embedded Swift 'nowait' on a synchronous method of a plain actor
// or of a global actor lowers to a direct call of '_enqueueOneway' /
// '_enqueueOnewayIsolatedAny' with a synchronous closure: no 'createAsyncTask'
// and no 'hop_to_executor' at the call site, and no async funclets in the
// caller or in the enqueued closure

import _Concurrency

actor Counter {
  var n = 0
  func bump(_ by: Int) { n += by }
}

@globalActor actor Background {
  static let shared = Background()
}

@Background var backgroundTotal = 0

@Background func note(_ by: Int) { backgroundTotal += by }

func nowaitPlain(_ c: Counter, _ x: Int) {
  nowait c.bump(x)
}

func nowaitGlobal(_ x: Int) {
  nowait note(x)
}

@main struct Main {
  static func main() async {
    let c = Counter()
    nowaitPlain(c, 1)
    nowaitGlobal(2)
  }
}

// ==== -----------------------------------------------------------------------
// MARK: SIL

// PLAIN-LABEL: sil {{.*}}@$e4main11nowaitPlain{{.*}}F : $@convention(thin) (@guaranteed Counter, Int) -> () {
// PLAIN-NOT: createAsyncTask
// PLAIN-NOT: hop_to_executor
// PLAIN: function_ref @{{.*}}14_enqueueOneway2on_
// PLAIN-NOT: createAsyncTask
// PLAIN-NOT: hop_to_executor
// PLAIN: end sil function '$e4main11nowaitPlain{{.*}}F'

// The enqueued closure is synchronous and isolated to its actor parameter,
// so it calls the method directly
// CLOSURE-LABEL: sil {{.*}}@$e4main11nowaitPlain{{.*}}U_ : $@convention(thin) {{.*}}(@sil_isolated @guaranteed {{.*}}, Int) -> () {{.*}}{
// CLOSURE-NOT: hop_to_executor
// CLOSURE: function_ref @$e4main7CounterC4bump
// CLOSURE-NOT: hop_to_executor
// CLOSURE: end sil function '$e4main11nowaitPlain{{.*}}U_'

// GLOBAL-LABEL: sil {{.*}}@$e4main12nowaitGlobal{{.*}}F : $@convention(thin) (Int) -> () {
// GLOBAL-NOT: createAsyncTask
// GLOBAL-NOT: hop_to_executor
// GLOBAL: function_ref @{{.*}}25_enqueueOnewayIsolatedAny
// GLOBAL-NOT: createAsyncTask
// GLOBAL-NOT: hop_to_executor
// GLOBAL: end sil function '$e4main12nowaitGlobal{{.*}}F'

// ==== -----------------------------------------------------------------------
// MARK: IR

// IR-DAG: define {{.*}}@{{"?}}$e4main11nowaitPlain{{[^"(]*}}F{{"?}}(
// IR-DAG: define {{.*}}@{{"?}}$e4main12nowaitGlobal{{[^"(]*}}F{{"?}}(

// NOFUNCLET-NOT: nowaitPlain{{[^" (,]*}}T{{[QY]}}{{[0-9]+}}_
// NOFUNCLET-NOT: nowaitGlobal{{[^" (,]*}}T{{[QY]}}{{[0-9]+}}_
// NOFUNCLET-NOT: CounterC4bump{{[^" (,]*}}T{{[QY]}}{{[0-9]+}}_
// NOFUNCLET-NOT: 4note{{[^" (,]*}}T{{[QY]}}{{[0-9]+}}_
// The operation of the task that '_enqueueOnewayUnchecked' creates is a
// synchronous closure ('createSynchronousDiscardingTask'), so nothing in
// the '_enqueueOneway' family is async: no async operation, reabstraction
// thunk or partial application forwarder, and so no suspend/resume funclet.
// The async fallback operation '_unsafeInheritExecutor_onewayOperation', for
// runtimes which cannot run a synchronous task operation, is not emitted
// NOFUNCLET-NOT: _unsafeInheritExecutor_oneway
// NOFUNCLET-NOT: _enqueueOneway{{[^" (,]*}}Ya
// NOFUNCLET-NOT: _enqueueOneway{{[^" (,]*}}T{{[QY]}}{{[0-9]+}}_
