# Witnesses from hidden imports (WitnessFromHiddenImport)

Diagnostics that identify protocol conformances that are visible to clients but are satisfied by declarations from modules that clients can't see.

## Overview

A conformance of a public type to a public protocol is part of the public interface of a module. Each requirement of the protocol must be satisfied by a declaration, called a _witness_. When the witness is a member declared in another module, that module must be imported at least as visibly as the conformance. For example:

```swift
// Library `Shapes`
public import Geometry
internal import GeometryExtras // Declares 'Point.magnitude'

public protocol Measurable {
  var magnitude: Double { get }
}

extension Point: Measurable {} // warning: cannot use property 'magnitude' to satisfy a requirement of protocol 'Measurable' in a public or '@usableFromInline' conformance; 'GeometryExtras' was not imported publicly; this will be an error in a future Swift language mode
```

The module interface of `Shapes` doesn't import `GeometryExtras`, so `magnitude` isn't visible when the conformance is type-checked as part of the interface. The compiler may then select a different witness, or fail to build the interface.

## How to fix

Import the module that declares the witness publicly, so that clients can see it:

```swift
public import GeometryExtras
```
