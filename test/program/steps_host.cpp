// The device source for the C++ compiler of the host, one marker at a time.
#include "steps_device.h"

extern "C" void step_on_host(int kind, const table_t *t, state_t *s, int take, int *good) {
  bool done = false;
  if (kind == 0) {
    step_plain(*t, *s, take != 0, done);
  } else {
    step_curved(*t, *s, take != 0, done);
  }
  *good = done;
}
