#define _GNU_SOURCE
#include <errno.h>
#include <fcntl.h>
#include <lean/lean.h>
#include <stdint.h>
#include <stdio.h>
#include <string.h>
#include <sys/stat.h>
#include <unistd.h>

/* File access for the graph directory that cannot be redirected by a symbolic link.
 *
 * Checking a path and then opening it by name leaves a window in which whoever else can
 * write to the directory swaps the file for a link (or a FIFO, or a device). Here the
 * directory is opened once without following a link, every file is reached relative to
 * that descriptor, again without following a link, and what was opened is inspected
 * through its descriptor, so what is checked is what is read or replaced. */

static lean_obj_res fs_error(const char *what, int errnum) {
  char errbuf[128];
  const char *errstr = "unknown error";
#if defined(__GLIBC__) && defined(_GNU_SOURCE)
  const char *res = strerror_r(errnum, errbuf, sizeof errbuf);
  if (res != NULL) {
    errstr = res;
  }
#else
  if (strerror_r(errnum, errbuf, sizeof errbuf) == 0) {
    errstr = errbuf;
  }
#endif
  char message[256];
  snprintf(message, sizeof message, "%s: %s", what, errstr);
  return lean_io_result_mk_error(lean_mk_io_user_error(lean_mk_string(message)));
}

/* Open `dir` itself (never the target of a link in its place). */
static int open_dir(const char *dir) {
  return open(dir, O_RDONLY | O_DIRECTORY | O_NOFOLLOW | O_CLOEXEC);
}

static lean_obj_res dir_error(int errnum) {
  if (errnum == ELOOP || errnum == ENOTDIR) {
    return lean_io_result_mk_error(lean_mk_io_user_error(
        lean_mk_string("refusing to go through a symbolic link or non-directory")));
  }
  return fs_error("cannot open the directory", errnum);
}

/* Create the directory `path`, readable by its owner alone from the start (`0700`). */
LEAN_EXPORT lean_obj_res lean_fs_mkdir_private(b_lean_obj_arg path) {
  if (mkdir(lean_string_cstr(path), 0700) == -1) {
    return fs_error("cannot create the directory", errno);
  }
  return lean_io_result_mk_ok(lean_box(0));
}

/* Read the regular file `file` of the directory `dir`: at most `max_bytes` of it, and
 * nothing at all if it is larger, a symbolic link, or not a regular file. */
LEAN_EXPORT lean_obj_res lean_fs_read_regular(b_lean_obj_arg dir, b_lean_obj_arg file,
                                              uint64_t max_bytes) {
  int dfd = open_dir(lean_string_cstr(dir));
  if (dfd == -1) {
    return dir_error(errno);
  }
  /* O_NONBLOCK: opening a FIFO put in the file's place must not wait for a writer. */
  int fd = openat(dfd, lean_string_cstr(file), O_RDONLY | O_NOFOLLOW | O_NONBLOCK | O_CLOEXEC);
  int open_errno = errno;
  close(dfd);
  if (fd == -1) {
    return fs_error("cannot open the file", open_errno);
  }
  struct stat st;
  if (fstat(fd, &st) == -1) {
    int e = errno;
    close(fd);
    return fs_error("cannot inspect the file", e);
  }
  if (!S_ISREG(st.st_mode)) {
    close(fd);
    return fs_error("not a regular file", EINVAL);
  }
  if (st.st_size < 0 || (uint64_t)st.st_size > max_bytes) {
    close(fd);
    return fs_error("the file is too large", EFBIG);
  }
  /* The size seen above bounds the read, so a file that grows meanwhile cannot exceed it. */
  size_t size = (size_t)st.st_size;
  lean_obj_res bytes = lean_alloc_sarray(1, 0, size);
  uint8_t *data = lean_sarray_cptr(bytes);
  size_t total = 0;
  while (total < size) {
    ssize_t n = read(fd, data + total, size - total);
    if (n == 0) {
      break;
    }
    if (n < 0) {
      if (errno == EINTR) {
        continue;
      }
      int e = errno;
      close(fd);
      lean_dec(bytes);
      return fs_error("cannot read the file", e);
    }
    total += (size_t)n;
  }
  close(fd);
  lean_to_sarray(bytes)->m_size = total;
  return lean_io_result_mk_ok(bytes);
}

/* Replace the file `file` of the directory `dir` by `data`: written to the new, owner-only
 * (`0600`) file `temp` beside it, flushed to disk, and renamed into place. A link or
 * anything else that is not a regular file is never replaced, and `temp` is removed again
 * if the write fails. */
LEAN_EXPORT lean_obj_res lean_fs_write_private(b_lean_obj_arg dir, b_lean_obj_arg temp,
                                               b_lean_obj_arg file, b_lean_obj_arg data) {
  const char *temp_name = lean_string_cstr(temp);
  const char *file_name = lean_string_cstr(file);
  int dfd = open_dir(lean_string_cstr(dir));
  if (dfd == -1) {
    return dir_error(errno);
  }
  struct stat st;
  if (fstatat(dfd, file_name, &st, AT_SYMLINK_NOFOLLOW) == 0 && !S_ISREG(st.st_mode)) {
    close(dfd);
    return lean_io_result_mk_error(lean_mk_io_user_error(
        lean_mk_string("refusing to overwrite a symbolic link or non-regular file")));
  }
  int fd = openat(dfd, temp_name, O_WRONLY | O_CREAT | O_EXCL | O_NOFOLLOW | O_CLOEXEC, 0600);
  if (fd == -1) {
    int e = errno;
    close(dfd);
    return fs_error("cannot create the temporary file", e);
  }
  const uint8_t *bytes = lean_sarray_cptr(data);
  size_t size = lean_sarray_size(data);
  size_t total = 0;
  int failure = 0;
  /* The mode asked for above is subject to the umask only by removal; make it exact. */
  if (fchmod(fd, 0600) == -1) {
    failure = errno;
  }
  while (failure == 0 && total < size) {
    ssize_t n = write(fd, bytes + total, size - total);
    if (n < 0) {
      if (errno == EINTR) {
        continue;
      }
      failure = errno;
    } else {
      total += (size_t)n;
    }
  }
  if (failure == 0 && fsync(fd) == -1) {
    failure = errno;
  }
  if (close(fd) == -1 && failure == 0) {
    failure = errno;
  }
  if (failure == 0 && renameat(dfd, temp_name, dfd, file_name) == -1) {
    failure = errno;
  }
  if (failure != 0) {
    unlinkat(dfd, temp_name, 0);
    close(dfd);
    return fs_error("cannot write the file", failure);
  }
  /* Best effort: make the rename itself durable. */
  fsync(dfd);
  close(dfd);
  return lean_io_result_mk_ok(lean_box(0));
}
