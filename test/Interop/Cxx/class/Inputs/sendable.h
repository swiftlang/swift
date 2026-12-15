#include "swift/bridging"

struct HasPrivatePointerField {
private:
  const int *ptr;
};

struct HasProtectedPointerField {
protected:
  const int *ptr;
};

struct HasPublicPointerField {
  const int *ptr;
};

struct HasPrivateIntField {
private:
  int i;
};

struct HasProtectedIntField {
protected:
  int i;
};

struct HasPublicIntField {
  int i;
};

struct HasReferenceField {
  int &r;
};

struct HasPrivateNonSendableField {
private:
  HasPrivatePointerField f;
};

struct HasProtectedNonSendableField {
protected:
  HasProtectedPointerField f;
};

struct HasPublicNonSendableField {
  HasPublicPointerField f;
};

struct HasPrivateSendableField {
private:
  HasPrivateIntField f;
};

struct HasProtectedSendableField {
protected:
  HasProtectedIntField f;
};

struct HasPublicSendableField {
  HasPublicIntField f;
};

struct DerivedFromHasPublicPointerField : HasPublicPointerField {};
struct DerivedFromHasPublicNonSendableField : HasPublicNonSendableField {};
struct DerivedFromHasPrivatePointerField : HasPrivatePointerField {};

struct DerivedPrivatelyFromHasPublicPointerField : private HasPublicPointerField {};
struct DerivedPrivatelyFromHasPublicNonSendableField : private HasPublicNonSendableField {};
struct DerivedPrivatelyFromHasPrivatePointerField : private HasPrivatePointerField {};

struct DerivedProtectedFromHasPublicPointerField : protected HasPublicPointerField {};
struct DerivedProtectedFromHasPublicNonSendableField : protected HasPublicNonSendableField {};
struct DerivedProtectedFromHasPrivatePointerField : protected HasPrivatePointerField {};

struct DerivedFromHasPublicSendableField : HasPublicSendableField {};
struct DerivedFromHasProtectedSendableField
    : protected HasProtectedSendableField {};
struct DerivedFromHasPrivateSendableField : private HasPrivateSendableField {};

class SendableKlass final {
public:
  void test() const {
  }
} __attribute__((swift_attr("~Copyable"))) __attribute__((swift_attr("@Sendable")));

template <typename T>
struct Box {
  T field;
};

typedef int *Ptr;

using BoxInt = Box<int>;
using BoxPtr = Box<Ptr>;

struct HasNonSendableTemplateField {
  BoxPtr f;
};
struct HasSendableTemplateField {
  BoxInt f;
};

struct __attribute__((swift_attr("~Copyable"))) NonCopyablePlain {
  int x;
};

struct __attribute__((swift_attr("~Copyable"))) NonCopyableWithPointer {
  int *p;
};

struct __attribute__((swift_attr("~Sendable"))) ExplicitlyNonSendable {
  int x;
};

// Fixed-size arrays store their elements.
struct HasIntArray {
  int a[4];
};

struct HasPointerArray {
  int *a[4];
};

struct HasTypedefPointerArray {
  Ptr a[4];
};

typedef int *PointerArray[4];
struct HasPointerArrayTypedef {
  PointerArray a;
};

struct HasMultiDimPointerArray {
  int *a[2][3];
};

struct HasNonSendableRecordArray {
  HasPublicPointerField a[2];
};

struct HasSendableRecordArray {
  HasPublicIntField a[2];
};

struct HasFlexiblePointerArray {
  int n;
  int *a[];
};

struct HasExplicitlyNonSendableField {
  ExplicitlyNonSendable f;
};

struct HasNestedExplicitlyNonSendableField {
  HasExplicitlyNonSendableField f;
};

struct DerivedFromExplicitlyNonSendable : ExplicitlyNonSendable {};

struct HasFunctionPointerField {
  void (*f)(void);
};

typedef void (*FunctionPointer)(int);

struct HasFunctionPointerTypedefField {
  FunctionPointer f;
};

struct HasFunctionReferenceField {
  void (&f)(void);
};

// Explicitly Sendable records are Sendable whatever they store, and so are
// the records that store them.
struct SWIFT_UNCHECKED_SENDABLE UncheckedSendableWithPointer {
  int *p;
};

struct HasUncheckedSendableField {
  UncheckedSendableWithPointer f;
};

struct HasUncheckedPtrToSendableField {
  UncheckedSendableWithPointer *f;
};

struct HasNestedUncheckedSendableField {
  HasUncheckedSendableField f;
};

struct HasUncheckedSendableArray {
  UncheckedSendableWithPointer a[2];
};

struct HasUncheckedSendableAndPointerField {
  UncheckedSendableWithPointer f;
  int *p;
};

struct DerivedFromUncheckedSendable : UncheckedSendableWithPointer {};
using BoxUncheckedSendable = Box<UncheckedSendableWithPointer>;

struct HasAtomicPointerField {
  _Atomic(int *) p;
};

struct SWIFT_IMMORTAL_REFERENCE ImmortalRef {
  int foo;
};

struct SWIFT_SHARED_REFERENCE(.retain, .release) SharedRef {
  mutable unsigned int counter = 0;
  void retain() const { ++counter; }
  void release() const {
    if (--counter)
      delete this;
  }
};

struct SWIFT_SHARED_REFERENCE(.retain, .release) SWIFT_UNCHECKED_SENDABLE
    SendableRef {
  mutable unsigned int counter = 0;
  void retain() const { ++counter; }
  void release() const {
    if (--counter)
      delete this;
  }
};

struct HoldsSendableRef {
  SendableRef *r;
};

struct HoldsNonSendableRef {
  SharedRef *r;
};
