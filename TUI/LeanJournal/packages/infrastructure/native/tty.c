#include <errno.h>
#include <lean/lean.h>
#include <signal.h>
#include <stdint.h>
#include <stdlib.h>
#include <sys/ioctl.h>
#include <termios.h>
#include <unistd.h>

static struct termios g_orig_termios;
static int g_raw_enabled = 0;
static int g_atexit_registered = 0;
static volatile sig_atomic_t g_resized = 0;

static void restore_terminal_atexit(void) {
  if (g_raw_enabled) {
    tcsetattr(STDIN_FILENO, TCSAFLUSH, &g_orig_termios);
    g_raw_enabled = 0;
  }
}

static void handle_sigwinch(int sig) {
  (void)sig;
  g_resized = 1;
}

LEAN_EXPORT lean_obj_res lean_tty_is_tty(void) {
  uint8_t ok = (isatty(STDIN_FILENO) && isatty(STDOUT_FILENO)) ? 1 : 0;
  return lean_io_result_mk_ok(lean_box(ok));
}

LEAN_EXPORT lean_obj_res lean_tty_enable_raw(void) {
  if (!isatty(STDIN_FILENO)) {
    return lean_io_result_mk_ok(lean_box_uint32(1));
  }
  if (g_raw_enabled) {
    return lean_io_result_mk_ok(lean_box_uint32(0));
  }
  if (tcgetattr(STDIN_FILENO, &g_orig_termios) == -1) {
    return lean_io_result_mk_ok(lean_box_uint32(2));
  }
  if (!g_atexit_registered) {
    atexit(restore_terminal_atexit);
    g_atexit_registered = 1;
  }

  struct termios raw = g_orig_termios;
  raw.c_iflag &= ~(unsigned long)(BRKINT | ICRNL | INPCK | ISTRIP | IXON);
  raw.c_oflag &= ~(unsigned long)(OPOST);
  raw.c_cflag |= (unsigned long)(CS8);
  raw.c_lflag &= ~(unsigned long)(ECHO | ICANON | IEXTEN | ISIG);
  raw.c_cc[VMIN] = 0;
  raw.c_cc[VTIME] = 1; /* 100 ms read timeout */

  if (tcsetattr(STDIN_FILENO, TCSAFLUSH, &raw) == -1) {
    return lean_io_result_mk_ok(lean_box_uint32(3));
  }

  struct sigaction sa = {0};
  sa.sa_handler = handle_sigwinch;
  sigemptyset(&sa.sa_mask);
  sa.sa_flags = 0;
  sigaction(SIGWINCH, &sa, NULL);

  g_raw_enabled = 1;
  g_resized = 0;
  return lean_io_result_mk_ok(lean_box_uint32(0));
}

LEAN_EXPORT lean_obj_res lean_tty_disable_raw(void) {
  restore_terminal_atexit();
  return lean_io_result_mk_ok(lean_box(0));
}

static int query_winsize_fd(int fd, uint32_t *rows, uint32_t *cols) {
  struct winsize ws;
  if (ioctl(fd, TIOCGWINSZ, &ws) == 0 && ws.ws_row > 0 && ws.ws_col > 0) {
    *rows = (uint32_t)ws.ws_row;
    *cols = (uint32_t)ws.ws_col;
    return 1;
  }
  return 0;
}

LEAN_EXPORT lean_obj_res lean_tty_get_size(void) {
  uint32_t rows = 24;
  uint32_t cols = 80;
  if (!query_winsize_fd(STDOUT_FILENO, &rows, &cols) &&
      !query_winsize_fd(STDIN_FILENO, &rows, &cols)) {
    query_winsize_fd(STDERR_FILENO, &rows, &cols);
  }
  uint64_t packed = (((uint64_t)rows) << 32) | (uint64_t)cols;
  return lean_io_result_mk_ok(lean_box_uint64(packed));
}

LEAN_EXPORT lean_obj_res lean_tty_poll_resized(void) {
  uint8_t was_resized = g_resized ? 1 : 0;
  g_resized = 0;
  return lean_io_result_mk_ok(lean_box(was_resized));
}

/* Returns:
 *   0..255 : byte read
 *   256    : timeout / interrupted (no byte available)
 *   257    : unrecoverable read error
 */
LEAN_EXPORT lean_obj_res lean_tty_read_byte(void) {
  unsigned char ch = 0;
  ssize_t n = read(STDIN_FILENO, &ch, 1);
  if (n == 1) {
    return lean_io_result_mk_ok(lean_box_uint32((uint32_t)ch));
  }
  if (n == 0 || errno == EINTR || errno == EAGAIN) {
    return lean_io_result_mk_ok(lean_box_uint32(256));
  }
  return lean_io_result_mk_ok(lean_box_uint32(257));
}
