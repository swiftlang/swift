// RUN: %target-swift-frontend -O -sil-verify-all -parse-as-library -emit-sil %s -o - | %FileCheck %s
// RUN: %target-swift-frontend -O -sil-verify-all -parse-as-library -emit-sil -Xllvm -sil-inline-removed-call-benefit=100 %s -o - | %FileCheck %s --check-prefix=LOOP

import _Differentiation

@differentiable(reverse, wrt: x)
func step(_ x: Float, _ flag: Bool) -> Float {
  flag ? x * x : x + x
}

@differentiable(reverse, wrt: x)
func repeated(_ x: Float, _ flag: Bool) -> Float {
  step(step(x, flag), flag)
}

// Specialize each branch pullback before composing the two calls.
// CHECK-LABEL: {{^}}// repeatedGradient(_:_:)
// CHECK-NOT:   partial_apply
// CHECK-NOT:   apply {{.*}} : $@callee_guaranteed
// CHECK:       } // end sil function
public func repeatedGradient(_ x: Float, _ flag: Bool) -> Float {
  gradient(at: x) { repeated($0, flag) }
}

public protocol Provider { func coefficient() -> Float }

@differentiable(reverse, wrt: x)
func weightedLeaf(_ x: Float, _ p: any Provider) -> Float {
  var y = p.coefficient() * x * x
  y += p.coefficient() * x
  y += p.coefficient() * x
  return y + p.coefficient() * x
}

@differentiable(reverse, wrt: x)
func weighted(_ x: inout Float, _ flag: Bool, _ p: any Provider) {
  if flag { x = -x }
  x = weightedLeaf(x, p)
}

// A large leaf must leave room for the outer VJP to inline into the gradient.
// CHECK-LABEL: {{^}}// fullWeighted(_:_:_:)
// CHECK-NOT:   partial_apply
// CHECK-NOT:   apply {{.*}} : $@callee_guaranteed
// CHECK-NOT:   function_ref {{.*}}TJ{{[pr]}}
// CHECK:       } // end sil function
public func fullWeighted(_ x: Float, _ flag: Bool, _ p: any Provider) -> Float {
  gradient(at: x) { x in
    var y = x
    weighted(&y, flag, p)
    return y
  }
}

@differentiable(reverse, wrt: x)
func leaf(_ x: Float, _ p: any Provider) -> Float { x * x * p.coefficient() }

@differentiable(reverse, wrt: x)
func child(_ x: Float, _ flag: Bool, _ p: any Provider) -> Float {
  if flag { return leaf(x, p) }
  let y = leaf(x, p)
  return y + y
}

@differentiable(reverse, wrt: x)
func parent(_ x: Float, _ flag: Bool, _ p: any Provider) -> Float {
  child(child(x, flag, p), flag, p)
}

// Expose the straight-line leaf captures in the caller's branch tracing enum.
// CHECK-LABEL: {{^}}// fullNested(_:_:_:)
// CHECK-NOT:   alloc_{{ref|box|existential_box}}
// CHECK-NOT:   partial_apply
// CHECK-NOT:   apply {{.*}} : $@callee_guaranteed
// CHECK-NOT:   function_ref {{.*}}TJ{{[pr]}}
// CHECK:       } // end sil function
public func fullNested(_ x: Float, _ flag: Bool, _ p: any Provider) -> Float {
  gradient(at: x) { parent($0, flag, p) }
}

// With an inout primal, the VJP returns just its bound pullback.
// CHECK-LABEL: {{^}}// reverse-mode derivative of inplaceScaledSquare(_:_:_:)
// CHECK-NOT:   partial_apply
// CHECK:       // function_ref specialized pullback of inplaceScaledSquare
// CHECK:       [[BOUND:%[0-9]+]] = partial_apply
// CHECK-NEXT:  return [[BOUND]]
// CHECK-LABEL: {{^}}// specialized pullback of inplaceScaledSquare(_:_:_:)
// CHECK-NOT:   apply {{.*}} : $@callee_guaranteed
// CHECK:       } // end sil function
@differentiable(reverse, wrt: x)
public func inplaceScaledSquare(_ x: inout Float, _ flag: Bool, _ p: any Provider) {
  if flag { x = -x }
  x = leaf(x, p)
}

@differentiable(reverse)
func square(_ x: inout Float) { x *= x }

// CHECK-LABEL: {{^}}// specialized pullback of branchTwoCalls(_:_:)
// CHECK-NOT:   apply {{.*}} : $@callee_guaranteed
// CHECK:       } // end sil function
@differentiable(reverse, wrt: x)
public func branchTwoCalls(_ x: inout Float, _ flag: Bool) {
  square(&x)
  if flag { x *= x }
  square(&x)
}

public var iterationCount = 3

@differentiable(reverse)
func halvingLoop(_ x: Float) -> Float {
  var y = x
  for _ in 0..<iterationCount { y *= 0.5 }
  return y
}

@differentiable(reverse)
func forwardHalvingLoop(_ x: inout Float) { x = halvingLoop(x) }

// Bind the runtime loop context directly in the wrapper's pullback.
// CHECK-LABEL: {{^}}// reverse-mode derivative of throughHalvingLoop(_:)
// CHECK:       [[CTX:%[0-9]+]] = builtin "autoDiffCreateLinearMapContextWithType"
// CHECK:       // function_ref specialized pullback of throughHalvingLoop
// CHECK:       partial_apply {{.*}}([[CTX]]) : $@convention(thin) (Float, @owned Builtin.NativeObject) -> Float
// CHECK:       } // end sil function
@differentiable(reverse)
public func throughHalvingLoop(_ x: Float) -> Float {
  var value = x
  forwardHalvingLoop(&value)
  return value
}

@differentiable(reverse, wrt: x)
func branchingLoop(_ x: Float, _ flag: Bool) -> Float {
  if flag { return halvingLoop(x) }
  return x * x
}

// Bind the specialized branch enum directly in the outer pullback.
// CHECK-LABEL: {{^}}// reverse-mode derivative of throughBranchingLoop(_:_:)
// CHECK-NOT:   partial_apply
// CHECK:       // function_ref specialized pullback of throughBranchingLoop
// CHECK:       [[PB:%[0-9]+]] = partial_apply {{.*}}_spec_
// CHECK-NEXT:  [[PAIR:%[0-9]+]] = tuple ({{.*}}, [[PB]])
// CHECK-NEXT:  return [[PAIR]]
@differentiable(reverse, wrt: x)
public func throughBranchingLoop(_ x: Float, _ flag: Bool) -> Float {
  branchingLoop(x, flag)
}

// Even when the loop call is profitable, specialize the preceding branch first.
// LOOP-LABEL: {{^}}// reverse-mode derivative of branchThenLoop(_:_:)
// LOOP-NOT:   partial_apply
// LOOP:       = tuple $(predecessor: {{.*}}, (Float, Float))
// LOOP-NEXT:  {{.*}} = enum {{.*}}_spec_
// LOOP-LABEL: } // end sil function
@differentiable(reverse, wrt: x)
public func branchThenLoop(_ x: Float, _ flag: Bool) -> Float {
  halvingLoop(flag ? x * x : x + x)
}
