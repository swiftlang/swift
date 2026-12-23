# ``Swift/AsyncSequence``

## Topics

### Creating an Asynchronous Iterator 

- ``makeAsyncIterator()``

### Implementing the Asynchronous Iterator

- ``Element``
- ``Failure``
- ``AsyncIterator``
- ``Swift/AsyncIteratorProtocol``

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
- ``Swift/AsyncPrefixSequence``
- ``prefix(while:)-2xy95``
- ``Swift/AsyncPrefixWhileSequence``
- ``prefix(while:)-6yp5n``
- ``Swift/AsyncThrowingPrefixWhileSequence``

### Excluding Elements

- ``dropFirst(_:)``
- ``Swift/AsyncDropFirstSequence``
- ``drop(while:)-9sp3b``
- ``Swift/AsyncDropWhileSequence``
- ``drop(while:)-67kgo``
- ``Swift/AsyncThrowingDropWhileSequence``
- ``filter(_:)-435af``
- ``Swift/AsyncFilterSequence``
- ``filter(_:)-2cc0l``
- ``Swift/AsyncThrowingFilterSequence``

### Transforming a Sequence

- ``map(_:)-1q1k3``
- ``Swift/AsyncMapSequence``
- ``map(_:)-70wgb``
- ``Swift/AsyncThrowingMapSequence``
- ``compactMap(_:)-gfdq``
- ``Swift/AsyncCompactMapSequence``
- ``compactMap(_:)-1f8zn``
- ``Swift/AsyncThrowingCompactMapSequence``
- ``Swift/AsyncFlatMapSequence``
- ``flatMap(_:)-5rn1j``
- ``flatMap(_:)-54rrt``
- ``flatMap(_:)-4bl9a``
- ``flatMap(_:)->AsyncThrowingFlatMapSequence<Self,SegmentOfResult>``
- ``Swift/AsyncThrowingFlatMapSequence``
- ``reduce(_:_:)``
- ``reduce(into:_:)``
