# ``Swift/AsyncStream``

## Topics

### Creating a Continuation-Based Stream

- ``init(_:bufferingPolicy:_:)``
- ``makeStream(of:bufferingPolicy:)``
- ``Continuation/BufferingPolicy``
- ``Continuation``

### Creating a Stream from an Asynchronous Function

- ``init(unfolding:onCancel:)``

### Finding Elements

- ``contains(_:)``
- ``contains(where:)``
- ``allSatisfy(_:)``
- ``first(where:)``
- ``min()``
- ``min(by:)``
- ``max()``
- ``max(by:)``

### Selecting Elements

- ``prefix(_:)``
- ``prefix(while:)``

### Excluding Elements

- ``dropFirst(_:)``
- ``drop(while:)``
- ``filter(_:)``

### Transforming a Sequence

- ``map(_:)-58nsf``
- ``map(_:)-4a4la``
- ``compactMap(_:)-7mgjd``
- ``compactMap(_:)-944op``
- ``flatMap(_:)-vhhr``
- ``reduce(_:_:)``
- ``reduce(into:_:)``

### Creating an Iterator

- ``makeAsyncIterator()``
- ``Iterator``
