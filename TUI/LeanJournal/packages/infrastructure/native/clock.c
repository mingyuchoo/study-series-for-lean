#include <lean/lean.h>
#include <stdint.h>
#include <time.h>

/* Returns today's local date packed as (year << 16) | (month << 8) | day. */
LEAN_EXPORT lean_obj_res lean_clock_local_date(void) {
  time_t now = time(NULL);
  struct tm local = {0};
  /* On failure or out-of-range year, fall back to the epoch, never to stack garbage or wraparound. */
  if (now == (time_t)-1 || localtime_r(&now, &local) == NULL ||
      local.tm_year < -1900 || local.tm_year > 999999 || local.tm_mon < 0 ||
      local.tm_mon > 11 || local.tm_mday < 1 || local.tm_mday > 31) {
    local.tm_year = 70;
    local.tm_mon = 0;
    local.tm_mday = 1;
  }
  int64_t year = (int64_t)local.tm_year + 1900;
  uint64_t packed = (((uint64_t)year) << 16) |
                    (((uint64_t)(local.tm_mon + 1)) << 8) |
                    (uint64_t)local.tm_mday;
  return lean_io_result_mk_ok(lean_box_uint64(packed));
}
