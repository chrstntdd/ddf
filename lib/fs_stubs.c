#define _GNU_SOURCE
#include <errno.h>
#include <stdio.h>
#include <fcntl.h>
#include <sys/stat.h>

#include <caml/alloc.h>
#include <caml/memory.h>
#include <caml/mlvalues.h>
#include <caml/signals.h>
#include <caml/unixsupport.h>

#if defined(__APPLE__)
static int exclusive_rename(const char *src, const char *dst) {
  return renamex_np(src, dst, RENAME_EXCL);
}
#elif defined(__linux__) && defined(RENAME_NOREPLACE)
static int exclusive_rename(const char *src, const char *dst) {
  return renameat2(AT_FDCWD, src, AT_FDCWD, dst, RENAME_NOREPLACE);
}
#else
static int exclusive_rename(const char *src, const char *dst) {
  (void)src;
  (void)dst;
  errno = ENOSYS;
  return -1;
}
#endif

/* Some filesystems lack the exclusive flag. There, check and rename: the
   window between the two is the best this filesystem allows. */
static int rename_noreplace(const char *src, const char *dst) {
  struct stat st;
  if (exclusive_rename(src, dst) == 0) return 0;
  if (errno != EINVAL && errno != ENOSYS && errno != ENOTSUP) return -1;
  if (lstat(dst, &st) == 0) {
    errno = EEXIST;
    return -1;
  }
  if (errno != ENOENT) return -1;
  return rename(src, dst);
}

CAMLprim value ddf_rename_noreplace(value src, value dst) {
  CAMLparam2(src, dst);
  caml_unix_check_path(src, "rename_noreplace");
  caml_unix_check_path(dst, "rename_noreplace");
  char *s = caml_stat_strdup(String_val(src));
  char *d = caml_stat_strdup(String_val(dst));
  caml_enter_blocking_section();
  int rc = rename_noreplace(s, d);
  int err = errno;
  caml_leave_blocking_section();
  caml_stat_free(s);
  caml_stat_free(d);
  if (rc != 0) {
    errno = err;
    caml_uerror("rename_noreplace", dst);
  }
  CAMLreturn(Val_unit);
}

CAMLprim value ddf_is_macos(value unit) {
  (void)unit;
#if defined(__APPLE__)
  return Val_true;
#else
  return Val_false;
#endif
}
