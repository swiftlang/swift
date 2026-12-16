# ``Swift/AsyncThrowingStream``

## Topics

### Creating a Continuation-Based Stream

- ``Swift/AsyncThrowingStream/init(_:bufferingPolicy:_:)``
- ``Swift/AsyncThrowingStream/makeStream(of:throwing:bufferingPolicy:)``
- ``Swift/AsyncThrowingStream/Continuation/BufferingPolicy``
- ``Swift/AsyncThrowingStream/Continuation``

### Creating a Stream from an Asynchronous Function

- ``Swift/AsyncThrowingStream/init(unfolding:)``

### Finding Elements

- ``Swift/AsyncThrowingStream/contains(_:)``
- ``Swift/AsyncThrowingStream/contains(where:)``
- ``Swift/AsyncThrowingStream/allSatisfy(_:)``
- ``Swift/AsyncThrowingStream/first(where:)``
- ``Swift/AsyncThrowingStream/min()``
- ``Swift/AsyncThrowingStream/min(by:)``
- ``Swift/AsyncThrowingStream/max()``
- ``Swift/AsyncThrowingStream/max(by:)``

### Selecting Elements

- ``Swift/AsyncThrowingStream/prefix(_:)``
- ``Swift/AsyncThrowingStream/prefix(while:)``

### Excluding Elements

- ``Swift/AsyncThrowingStream/dropFirst(_:)``
- ``Swift/AsyncThrowingStream/drop(while:)``
- ``Swift/AsyncThrowingStream/filter(_:)``

### Transforming a Sequence

- ``Swift/AsyncThrowingStream/map(_:)-4a4ke``
- ``Swift/AsyncThrowingStream/map(_:)-58nrj``
- ``Swift/AsyncThrowingStream/compactMap(_:)-7mgih``
- ``Swift/AsyncThrowingStream/compactMap(_:)-944nt``
- ``Swift/AsyncThrowingStream/flatMap(_:)-vhin``
- ``Swift/AsyncThrowingStream/reduce(_:_:)``
- ``Swift/AsyncThrowingStream/reduce(into:_:)``

### Creating an Iterator

- ``Swift/AsyncThrowingStream/makeAsyncIterator()``
- ``Swift/AsyncThrowingStream/Iterator``
