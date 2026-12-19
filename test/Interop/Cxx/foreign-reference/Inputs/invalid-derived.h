template <class T> struct Wrapper {};

struct Incomplete;

struct __attribute__((swift_attr("import_reference"))) Base {};

/// Invalid because it has a field of incomplete type.
struct Derived : Base {
  typedef Wrapper<void(Derived *)> Next;
  Incomplete i;
};
