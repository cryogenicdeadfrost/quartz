/* Native OS CSPRNG bridge for quartz.unix — zero third-party C libraries.
 * - Windows : BCryptGenRandom via dynamic LoadLibraryA("bcrypt.dll")
 *             (falls back to advapi32.dll RtlGenRandom / SystemFunction036)
 * - macOS/BSD: arc4random_buf(3)
 * - Linux   : getrandom(2) syscall with /dev/urandom fallback on ENOSYS
 * - POSIX   : /dev/urandom
 */

#include <caml/mlvalues.h>
#include <caml/memory.h>
#include <caml/alloc.h>
#include <caml/fail.h>
#include <stdint.h>
#include <stddef.h>

#if defined(_WIN32)
#include <windows.h>

typedef long (WINAPI *bcrypt_gen_random_fn)(void *, unsigned char *, unsigned long, unsigned long);
typedef unsigned char (WINAPI *rtl_gen_random_fn)(void *, unsigned long);

#ifndef BCRYPT_USE_SYSTEM_PREFERRED_RNG
#define BCRYPT_USE_SYSTEM_PREFERRED_RNG 0x00000002UL
#endif

static int fill_os_random(unsigned char *buf, size_t len) {
  static bcrypt_gen_random_fn p_bcrypt = NULL;
  static rtl_gen_random_fn p_rtl = NULL;
  static int initialized = 0;

  if (!initialized) {
    HMODULE h_bcrypt = LoadLibraryA("bcrypt.dll");
    if (h_bcrypt) {
      p_bcrypt = (bcrypt_gen_random_fn)(void *)GetProcAddress(h_bcrypt, "BCryptGenRandom");
    }
    if (!p_bcrypt) {
      HMODULE h_adv = LoadLibraryA("advapi32.dll");
      if (h_adv) {
        p_rtl = (rtl_gen_random_fn)(void *)GetProcAddress(h_adv, "SystemFunction036");
      }
    }
    initialized = 1;
  }

  if (p_bcrypt) {
    return p_bcrypt(NULL, buf, (unsigned long)len, BCRYPT_USE_SYSTEM_PREFERRED_RNG) == 0 ? 0 : -1;
  }
  if (p_rtl) {
    return p_rtl(buf, (unsigned long)len) ? 0 : -1;
  }
  return -1;
}

static const char *csprng_name(void) { return "win32-bcrypt"; }

#elif defined(__APPLE__) || defined(__FreeBSD__) || defined(__OpenBSD__) || defined(__NetBSD__)
#include <stdlib.h>

static int fill_os_random(unsigned char *buf, size_t len) {
  arc4random_buf(buf, len);
  return 0;
}

static const char *csprng_name(void) { return "bsd-arc4random"; }

#else
#include <errno.h>
#include <fcntl.h>
#include <unistd.h>
#if defined(__linux__)
#include <sys/syscall.h>
#endif

static int fill_urandom(unsigned char *buf, size_t len) {
  int fd = open("/dev/urandom", O_RDONLY);
  if (fd < 0) return -1;
  size_t done = 0;
  while (done < len) {
    ssize_t r = read(fd, buf + done, len - done);
    if (r < 0) {
      if (errno == EINTR) continue;
      close(fd);
      return -1;
    }
    if (r == 0) {
      close(fd);
      return -1;
    }
    done += (size_t)r;
  }
  close(fd);
  return 0;
}

static int fill_os_random(unsigned char *buf, size_t len) {
#if defined(__linux__) && defined(SYS_getrandom)
  size_t done = 0;
  while (done < len) {
    long r = syscall(SYS_getrandom, buf + done, len - done, 0);
    if (r < 0) {
      if (errno == EINTR) continue;
      if (errno == ENOSYS) return fill_urandom(buf, len);
      return -1;
    }
    done += (size_t)r;
  }
  return 0;
#else
  return fill_urandom(buf, len);
#endif
}

static const char *csprng_name(void) {
#if defined(__linux__) && defined(SYS_getrandom)
  return "linux-getrandom";
#else
  return "posix-urandom";
#endif
}
#endif

CAMLprim value quartz_os_random_bytes(value v_len) {
  CAMLparam1(v_len);
  CAMLlocal1(v_out);
  intnat len = Long_val(v_len);
  if (len < 0) caml_invalid_argument("Quartz.Unix_adapters.os_random_bytes: negative length");
  v_out = caml_alloc_string((mlsize_t)len);
  if (len > 0) {
    if (fill_os_random((unsigned char *)Bytes_val(v_out), (size_t)len) != 0) {
      caml_failwith("Quartz OS CSPRNG failed to generate random bytes");
    }
  }
  CAMLreturn(v_out);
}

CAMLprim value quartz_csprng_backend(value v_unit) {
  CAMLparam1(v_unit);
  CAMLreturn(caml_copy_string(csprng_name()));
}
