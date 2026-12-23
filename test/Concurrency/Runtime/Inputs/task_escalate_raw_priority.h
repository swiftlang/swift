#include <stddef.h>

__attribute__((swiftcall))
size_t swift_task_escalate(void *task, size_t newPriority);

static inline size_t escalateWithRawPriority(void *task, size_t newPriority) {
  return swift_task_escalate(task, newPriority);
}
