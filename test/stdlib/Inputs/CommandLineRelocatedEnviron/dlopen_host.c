#include <dlfcn.h>
#include <stdio.h>
#include <stdlib.h>

int main(int argc, char **argv) {
  if (argc < 2) {
    fprintf(stderr, "usage: %s <library> [args...]\n", argv[0]);
    return 1;
  }

  // Adding a new environment variable makes glibc copy the environment array
  // to the heap, so environ no longer points into the initial process stack
  // by the time the Swift runtime is loaded.
  setenv("SWIFT_COMMANDLINE_TEST_RELOCATED_ENVIRON", "1", 1);

  void *library = dlopen(argv[1], RTLD_NOW);
  if (!library) {
    fprintf(stderr, "dlopen failed: %s\n", dlerror());
    return 1;
  }

  void (*printArguments)(void) =
      (void (*)(void))dlsym(library, "printCommandLineArguments");
  if (!printArguments) {
    fprintf(stderr, "dlsym failed: %s\n", dlerror());
    return 1;
  }

  printArguments();
  return 0;
}
