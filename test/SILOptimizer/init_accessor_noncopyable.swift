// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// Valid noncopyable init accessors, without and with opaque values.
// RUN: %target-swift-frontend -emit-sil -sil-verify-all -module-name m %t/valid.swift -o /dev/null
// RUN: %target-swift-frontend -emit-sil -sil-verify-all -module-name m -enable-sil-opaque-values %t/valid.swift -o /dev/null

// Consuming an `initializes` property without reinitializing it isn't
// diagnosed yet; see init_accessor_noncopyable_consume.swift.

//--- valid.swift

struct Resource: ~Copyable {
  var id: Int
}

func sink(_ r: consuming Resource) {}

struct Holder: ~Copyable {
  var _r: Resource
  var r: Resource {
    @storageRestrictions(initializes: _r)
    init { _r = newValue }
    _read { yield _r }
  }

  init(id: Int) {
    self.r = Resource(id: id)
  }
}

// Consuming and then reinitializing is fine.
struct Reinitializing: ~Copyable {
  var _r: Resource
  var r: Resource {
    @storageRestrictions(initializes: _r)
    init {
      _r = newValue
      sink(_r)
      _r = Resource(id: 0)
    }
    _read { yield _r }
  }

  init(id: Int) {
    self.r = Resource(id: id)
  }
}

struct Pair: ~Copyable {
  var _a: Resource
  var _b: Resource
  var both: (Int, Int) {
    @storageRestrictions(initializes: _a, _b)
    init {
      _a = Resource(id: newValue.0)
      _b = Resource(id: newValue.1)
    }
    get { (_a.id, _b.id) }
  }

  init(a: Int, b: Int) {
    self.both = (a, b)
  }
}

//--- consume.swift

struct Resource: ~Copyable {
  var id: Int
}

func sink(_ r: consuming Resource) {}

struct Holder: ~Copyable {
  var _r: Resource
  var r: Resource {
    @storageRestrictions(initializes: _r)
    init {
      _r = newValue
      sink(_r)
    }
    _read { yield _r }
  }
}

// The exact wording is up to the fix; it must be an error that names `_r`.
// CHECK: consume.swift:{{[0-9]+}}:{{[0-9]+}}: error: {{.*}}'_r'
// CHECK-NOT: memory lifetime failure
