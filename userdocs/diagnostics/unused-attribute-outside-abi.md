# Unused attributes outside `@abi` (UnusedAttributeOutsideABI)

Warnings that identify attributes that only affect the ABI of a declaration, but are written on a declaration that has an `@abi` attribute instead of inside the `@abi` attribute.

## Overview

The `@abi` attribute specifies a declaration that provides the ABI of the declaration it's attached to, such as its mangled symbol name. Some attributes, such as `@_preInverseGenerics`, only affect the ABI of the declaration they're written on. On a declaration with an `@abi` attribute, the declaration inside `@abi(...)` determines the ABI, so such an attribute has no effect when it's written outside of `@abi(...)`. For example:

```swift
public struct Box<T: ~Copyable>: ~Copyable {}

extension Box where T: ~Copyable {
  @abi(func take())
  @_preInverseGenerics // warning: '@_preInverseGenerics' has no effect on a declaration with '@abi'; move it into '@abi'
  public func take() {}
}
```

## How to fix

- If the declaration inside `@abi(...)` doesn't have the attribute, move the attribute there:

  ```swift
  extension Box where T: ~Copyable {
    @abi(@_preInverseGenerics func take())
    public func take() {}
  }
  ```

- If the declaration inside `@abi(...)` already has the attribute, remove the attribute from the outer declaration.

Moving the attribute can change the mangled symbol name of the declaration. Make sure that the symbol name after the change matches the one that existing clients use.
