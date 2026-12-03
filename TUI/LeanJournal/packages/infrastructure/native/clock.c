#include <lean/lean.h>
#include <stdint.h>
#include <time.h>

/* Returns today's local date packed as (year << 16) | (month << 8) | day. */
LEAN_EXPORT lean_obj_res lean_clock_local_date(void) {
  time_t now = time(NULL);
  struct tm local;
  localtime_r(&now, &local);
  uint64_t packed = (((uint64_t)(local.tm_year + 1900)) << 16) |
                    (((uint64_t)(local.tm_mon + 1)) << 8) |
                    (uint64_t)local.tm_mday;
  return lean_io_result_mk_ok(lean_box_uint64(packed));
}
