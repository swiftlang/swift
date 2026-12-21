inline void unused(int x = 0) {}

inline bool isZero(int value = 0) { return value == 0; }
inline bool isNonZero(int value = 0) { return value != 0; }

inline bool isNil(int *ptr = nullptr) { return ptr == nullptr; }
inline bool isStrNil(const char *ptr = "") { return ptr == nullptr; }

static int *globalPtr = nullptr;
inline bool isGlobalNonNil(int *ptr = globalPtr) { return ptr; }

inline int sum(int a, int b = 1) { return a + b; }
inline int subtract(int a = 123, int b = 1) { return a - b; }

static int counter = 0;
inline bool isZeroCounter(int value = counter++) { return value == 0; }

struct ArgTy {
  int value;

  static ArgTy createNonZero() { return {1}; }
  static ArgTy createZero();
};
struct ArgTyNonPOD {
  int value;

  static ArgTyNonPOD createNonZero() { return {1}; }
  ~ArgTyNonPOD() {}
};

struct ArgTyView {
  ArgTy *ptr;
};
struct __attribute__((swift_attr("import_owned"))) ArgTyOwnedPtr {
  ArgTy *ptr;
};

struct __attribute__((swift_attr("import_reference"),
                      swift_attr("retain:immortal"),
                      swift_attr("release:immortal"))) ArgFRT {
  int value;
  ArgFRT(int value) : value(value) {}
};
static ArgFRT *globalFRT;
inline void createFRT() { globalFRT = new ArgFRT(123); }
inline void deleteFRT() { delete globalFRT; }

struct __attribute__((swift_attr("import_reference")))
__attribute__((swift_attr("retain:retainFn")))
__attribute__((swift_attr("release:releaseFn"))) ArgRefCounted {
  int value;
  int refCount = 1;
  ArgRefCounted(int value) : value(value) {}
  static ArgRefCounted *create() { return new ArgRefCounted(321); }
};
inline void retainFn(ArgRefCounted *a) { a->refCount++; }
inline void releaseFn(ArgRefCounted *a) { a->refCount--; }

inline bool isArgZero(ArgTy a = {0}) { return a.value == 0; }
inline bool isArgNonZero(ArgTy a = ArgTy::createNonZero()) { return a.value != 0; }
inline bool isArgZeroOutOfLine(ArgTy a = ArgTy::createZero()) { return a.value == 0; }

inline bool isArgZeroConstRef(const ArgTy &a = {0}) { return a.value == 0; }
inline bool isArgNonZeroConstRef(const ArgTy &a = ArgTy::createNonZero()) { return a.value == 0; }
inline bool isArgNonPODNonZeroConstRef(const ArgTyNonPOD &a = ArgTyNonPOD::createNonZero()) { return a.value == 0; }

inline bool isArgViewNull(ArgTyView a = {nullptr}) { return a.ptr == nullptr; }
inline bool isArgViewNullAnd(ArgTyView a = {nullptr}, bool second = true) { return a.ptr == nullptr && second; }
inline bool isArgViewNullAndReversed(bool second = true, ArgTyView a = {nullptr}) { return a.ptr == nullptr && second; }
inline bool isArgViewNullUnsafeParam(__attribute__((swift_attr("import_unsafe"))) ArgTyView a = {nullptr}) { return a.ptr == nullptr; }
inline bool isArgViewNullUnsafeFunc(ArgTyView a = {nullptr}) __attribute__((swift_attr("import_unsafe"))) { return a.ptr == nullptr; }
inline bool isArgOwnedPtrNull(ArgTyOwnedPtr a = {nullptr}) { return a.ptr == nullptr; }
inline bool isArgFRTNull(ArgFRT *a = nullptr) { return a == nullptr; }
inline int getArgFRTValue(ArgFRT *a = globalFRT) { return a->value; }
inline int getArgRefCountedValue(ArgRefCounted *a = ArgRefCounted::create()) { return a->value; }

struct HasMethodWithDefaultArg {
  bool isZero(int v = 0) const { return v == 0; }
  bool isNonZero(int v = sizeof(ArgTy)) const { return v != 0; }
  bool isNilPtr(int *v = nullptr) const { return v == nullptr; }
  bool isNilConstPtr(const int *v = nullptr) const { return v == nullptr; }
  bool isZeroConstRef(const int &v = 0) const { return v == 0; }
};

struct DerivedFromHasMethodWithDefaultArg : public HasMethodWithDefaultArg {};
struct DerivedFromDerivedFromHasMethodWithDefaultArg : public DerivedFromHasMethodWithDefaultArg {};

static constexpr int kVirtualDefaultValue = 42;

struct __attribute__((swift_attr("import_reference"),
                      swift_attr("retain:immortal"),
                      swift_attr("release:immortal")))
FRTWithVirtualMethodWithDefaultArg {
  virtual int sum(int a, int b = 5) { return a * 100 + b; }
  virtual int sumOfThree(int a = 1, int b = 2, int c = 3) {
    return a * 100 + b * 10 + c;
  }
  virtual int getValue(int a = kVirtualDefaultValue) { return a; }
  virtual const char *getStr(const char *s = nullptr) { return s; }
  int nonVirtualSum(int a, int b = 5) { return a * 100 + b; }
  virtual int overridden(int a = 1) { return a; }
};

struct __attribute__((swift_attr("import_reference"),
                      swift_attr("retain:immortal"),
                      swift_attr("release:immortal")))
DerivedFromFRTWithVirtualMethodWithDefaultArg
    : public FRTWithVirtualMethodWithDefaultArg {
  // C++ uses the default argument of the static type of the object.
  int overridden(int a = 2) override { return a + 1000; }
};

inline FRTWithVirtualMethodWithDefaultArg *getFRTWithVirtualMethod() {
  static FRTWithVirtualMethodWithDefaultArg value;
  return &value;
}

inline DerivedFromFRTWithVirtualMethodWithDefaultArg *
getDerivedFromFRTWithVirtualMethod() {
  static DerivedFromFRTWithVirtualMethodWithDefaultArg value;
  return &value;
}

inline FRTWithVirtualMethodWithDefaultArg *
getDerivedFromFRTWithVirtualMethodAsBase() {
  return getDerivedFromFRTWithVirtualMethod();
}

template <typename T>
struct __attribute__((swift_attr("import_reference"),
                      swift_attr("retain:immortal"),
                      swift_attr("release:immortal")))
TemplatedFRTWithVirtualMethodWithDefaultArg {
  virtual int dependent(T v = T(5)) { return v; }
  virtual int nonDependent(int v = 7) { return v; }
};
typedef TemplatedFRTWithVirtualMethodWithDefaultArg<int>
    TemplatedFRTWithVirtualMethodWithDefaultArgInt;

struct __attribute__((swift_attr("import_reference"),
                      swift_attr("retain:immortal"),
                      swift_attr("release:immortal")))
DerivedFromTemplatedFRTWithVirtualMethodWithDefaultArgLong
    : public TemplatedFRTWithVirtualMethodWithDefaultArg<long> {};

inline TemplatedFRTWithVirtualMethodWithDefaultArgInt *
getTemplatedFRTWithVirtualMethod() {
  static TemplatedFRTWithVirtualMethodWithDefaultArgInt value;
  return &value;
}

inline DerivedFromTemplatedFRTWithVirtualMethodWithDefaultArgLong *
getDerivedFromTemplatedFRTWithVirtualMethod() {
  static DerivedFromTemplatedFRTWithVirtualMethodWithDefaultArgLong value;
  return &value;
}

struct NotConstructibleFromInt {
  int value;
};

// The default argument can't be instantiated, so it should not be imported.
template <typename T>
struct __attribute__((swift_attr("import_reference"),
                      swift_attr("retain:immortal"),
                      swift_attr("release:immortal")))
TemplatedFRTWithVirtualMethodWithInvalidDefaultArg {
  virtual int invalidDefault(T v = T(5)) { return 1; }
};
typedef TemplatedFRTWithVirtualMethodWithInvalidDefaultArg<
    NotConstructibleFromInt>
    TemplatedFRTWithVirtualMethodWithInvalidDefaultArgNotConstructible;

struct HasStaticMethodWithDefaultArg {
  static int value;
  static bool isNonZero(int v = value);

  static int counter;
  static bool isNonZeroCounter(int v = counter++);

private:
  static int privateCounter;
public:
  static bool isNonZeroPrivateCounter(int v = privateCounter++);

  // This should not get a default value in Swift:
  static ArgTy &customTy;
  static bool isArgZeroRef(ArgTy &a = customTy) { return a.value == 0; }
};

struct HasStaticCallOperatorWithDefaultArgs {
  static int operator()(int a, int b = 2, int c = 3) {
    return a * 100 + b * 10 + c;
  }
};

struct DerivedFromHasStaticCallOperatorWithDefaultArgs
    : HasStaticCallOperatorWithDefaultArgs {};

struct HasCtorWithDefaultArg {
  int value;

  HasCtorWithDefaultArg(int a, int b = 456, int c = 123) : value(a + b + c) {}
};

// An unsafe projection of a self-contained type: this is imported twice, as
// the method and its migration stub, and the two imports have to share one
// default argument generator.
struct SelfContainedHasMethodWithDefaultArg {
  int x;
  SelfContainedHasMethodWithDefaultArg(
      const SelfContainedHasMethodWithDefaultArg &);

  int *withDefault(int a = 3);
};

template <typename T>
struct TemplatedHasMethodWithDefaultArg {
  bool isZero(T v = 0) const { return v == 0; }
  bool isNonZero(T v = T()) const { return v != 0; }
};
typedef TemplatedHasMethodWithDefaultArg<int> TemplatedHasMethodWithDefaultArgInt;
typedef TemplatedHasMethodWithDefaultArg<float> TemplatedHasMethodWithDefaultArgFloat;

struct DerivedFromTemplatedHasMethodWithDefaultArgFloat : TemplatedHasMethodWithDefaultArgFloat {};

inline int ambiguous(int a, int b = 1) { return a; }
inline int ambiguous(int a) { return a; }

inline int nonTrailing(int a, int b = 2) { return a + b; }
inline int nonTrailing(int a = 1, int b);

inline int takesUnnamedParam(int = 123) { return 456; }

// MARK: - Un-instantiatable default expressions

class NoDefinition;

template <typename A>
struct Base {};

template <typename A>
struct RequiresDef : Base<A> {
  A value;
};

template <typename T>
void invalidDefaultExpr(Base<T> x = RequiresDef<T>()) {}

template <typename T>
struct InvalidStruct {
  void invalidDefaultExprMethod(Base<T> x = RequiresDef<T>()) const {}
};
typedef InvalidStruct<NoDefinition> InvalidStructNoDef;

struct NonDefaultConstructible {
  int value;
  NonDefaultConstructible(int value) : value(value) {}
};

template <typename T>
struct HasTemplatedCtorWithDefaultArg {
  int value;
  HasTemplatedCtorWithDefaultArg(int a, T t = T()) : value(a) {}
};
typedef HasTemplatedCtorWithDefaultArg<int> HasTemplatedCtorWithDefaultArgInt;
typedef HasTemplatedCtorWithDefaultArg<NonDefaultConstructible>
    HasTemplatedCtorWithDefaultArgNonDefaultConstructible;
