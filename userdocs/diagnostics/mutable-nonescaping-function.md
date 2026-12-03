# Mutable non-escaping functions (MutableNonEscapingFunction)

Diagnostics that identify variables declared with `var` that hold a non-escaping function.

## Overview

A non-escaping function value doesn't own the context of its closure. The compiler manages the context's lifetime where the closure is formed, and copying the value doesn't keep the context alive. That's only safe if the value can't be used after the scope that forms it, but a `var` lets it be. So a variable that holds a non-escaping function must be declared with `let`. For example:

```swift
func chain(_ first: () -> Void) {
  var next = first // warning: 'next' must be declared with 'let' because it holds a non-escaping function
  for i in 1...2 {
    let previous = next
    next = {
      print(i)
      previous()
    }
  }
  next()
}
```

Assigning each new closure to `next` releases the context that `next` held before, but the new closure still calls it through `previous`. So calling `next()` after the loop uses contexts that are already released.

For an ordinary function type, this is a warning until a future language mode, when it becomes an error. For a `@once` or `@callable(once)` function type, it's always an error.

## How to fix

- Declare the variable with `let`, and declare a new constant for each function instead of reassigning a variable.

- If the function must outlive the scope that forms it, mark the parameter `@escaping`, so that the closure owns the values that it captures:

  ```swift
  func chain(_ first: @escaping () -> Void) {
    var next = first
    for i in 1...2 {
      let previous = next
      next = {
        print(i)
        previous()
      }
    }
    next()
  }
  ```
