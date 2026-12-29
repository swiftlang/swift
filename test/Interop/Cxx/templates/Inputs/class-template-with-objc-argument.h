template <typename T>
struct RetainPtr {
  void *ptr;
};

template <typename F>
struct CompletionHandler {
  void *ptr;
};

__attribute__((objc_root_class))
@interface Base
@end

@interface Menu : Base
@end

@interface Window : Base
@end

@protocol Proto1
@end

@protocol Proto2
@end

@interface GenericContainer<T> : Base
@end

using RetainPtrMenu = RetainPtr<Menu>;
using RetainPtrWindow = RetainPtr<Window>;
using RetainPtrMenuPtr = RetainPtr<Menu *>;
using RetainPtrWindowPtr = RetainPtr<Window *>;
using RetainPtrConstMenuPtr = RetainPtr<const Menu *>;
using RetainPtrId = RetainPtr<id>;
using RetainPtrIdProto = RetainPtr<id<Proto1>>;
using RetainPtrIdProtos = RetainPtr<id<Proto1, Proto2>>;
using RetainPtrClass = RetainPtr<Class>;
using RetainPtrClassProto = RetainPtr<Class<Proto1>>;
using RetainPtrClassProtos = RetainPtr<Class<Proto1, Proto2>>;
using RetainPtrMenuProto = RetainPtr<Menu<Proto1> *>;
using RetainPtrKindOfMenu = RetainPtr<__kindof Menu *>;
using RetainPtrGenericMenu = RetainPtr<GenericContainer<Menu *> *>;
using RetainPtrGenericWindow = RetainPtr<GenericContainer<Window *> *>;

using CompletionHandlerMenu = CompletionHandler<void(RetainPtr<Menu> &&)>;
using CompletionHandlerWindow = CompletionHandler<void(RetainPtr<Window> &&)>;

using RetainPtrUnsafeUnretainedId = RetainPtr<__unsafe_unretained id>;
using RetainPtrWeakId = RetainPtr<__weak id>;
using RetainPtrAutoreleasingId = RetainPtr<__autoreleasing id>;
