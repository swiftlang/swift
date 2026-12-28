# ``Swift/AsyncThrowingStream``

## Topics

### Creating a Continuation-Based Stream

- ``init(_:bufferingPolicy:_:)``
- ``makeStream(of:throwing:bufferingPolicy:)``
- ``Continuation/BufferingPolicy``
- ``Continuation``

### Creating a Stream from an Asynchronous Function

- ``init(unfolding:)``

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

- ``map(_:)-4a4ke``
- ``map(_:)-58nrj``
- ``compactMap(_:)-7mgih``
- ``compactMap(_:)-944nt``
- ``flatMap(_:)-vhin``
- ``reduce(_:_:)``
- ``reduce(into:_:)``

### Creating an Iterator

- ``makeAsyncIterator()``
- ``Iterator``
