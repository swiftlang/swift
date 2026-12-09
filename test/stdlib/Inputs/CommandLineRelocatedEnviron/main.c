#include <stdlib.h>

// Declared in CommandLineRelocatedEnviron.swift.
extern void checkCommandLine(int argc, char **argv);

// Adding a new environment variable makes glibc copy the environment array to
// the heap, so environ no longer points into the initial process stack.
__attribute__((constructor))
static void relocateEnviron(void) {
  setenv("SWIFT_COMMANDLINE_TEST_RELOCATED_ENVIRON", "1", 1);
}

int main(int argc, char **argv) {
  checkCommandLine(argc, argv);
  return 0;
}
