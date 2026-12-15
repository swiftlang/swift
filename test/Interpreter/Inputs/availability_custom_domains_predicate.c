#include <stdio.h>

// The predicate of a versioned custom availability domain. It pretends that
// version 2.1 of the domain is running, and logs each query that it answers.
int versioned_domain_is_available(unsigned major, unsigned minor,
                                  unsigned patch) {
  printf("query %u.%u.%u\n", major, minor, patch);
  fflush(stdout);

  if (major != 2)
    return major < 2;
  if (minor != 1)
    return minor < 1;
  return patch == 0;
}
