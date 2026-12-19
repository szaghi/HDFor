/* HDFor investigation tool (szaghi/HDFor#5): the system calls a process makes on some files, timed.
 *
 * Preloaded (LD_PRELOAD), it follows the descriptors of the files whose path contains HDFOR_TRACE_MATCH (".h5" unless
 * told) and, when such a descriptor is closed, appends one line to HDFOR_TRACE_DIR/trace-<rank>-<pid>.txt:
 *
 *   rank host file opened_at closed_at close_s writes bytes write_s write_max_s small_writes reads read_s
 *   truncates truncate_s syncs sync_s locks lock_s
 *
 * times in seconds (opened_at and closed_at of CLOCK_REALTIME, to put the ranks of several nodes in order), small writes
 * below 64 kB. It sees the calls of any library, whatever the language of its MPI bindings: Open MPI's Fortran bindings
 * call PMPI_* directly, so a PMPI library would not see HDFor's. scripts/trace_summary.py reads the lines.
 *
 * Build: cc -O2 -shared -fPIC -o libposix_trace.so scripts/posix_trace.c -ldl
 */
#define _GNU_SOURCE
#include <dlfcn.h>
#include <errno.h>
#include <fcntl.h>
#include <stdarg.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/syscall.h>
#include <sys/types.h>
#include <sys/uio.h>
#include <time.h>
#include <unistd.h>

#define MAX_FD 4096
#define SMALL 65536

typedef struct {
    int on;
    char path[512];
    double opened, write_s, write_max, read_s, truncate_s, sync_s, lock_s;
    long writes, small, reads, truncates, syncs, locks;
    long long bytes;
} stats_t;

static stats_t fds[MAX_FD];
static __thread int inside = 0; /* a call of ours: not traced */

static double now(clockid_t c) {
    struct timespec t;
    clock_gettime(c, &t);
    return (double)t.tv_sec + 1e-9 * (double)t.tv_nsec;
}

static const char *match(void) {
    const char *m = getenv("HDFOR_TRACE_MATCH");
    return (m && *m) ? m : ".h5";
}

static void track(int fd, const char *path) {
    if (fd < 0 || fd >= MAX_FD || path == NULL || strstr(path, match()) == NULL) return;
    memset(&fds[fd], 0, sizeof(stats_t));
    fds[fd].on = 1;
    strncpy(fds[fd].path, path, sizeof(fds[fd].path) - 1);
    fds[fd].opened = now(CLOCK_REALTIME);
}

static stats_t *tracked(int fd) {
    return (fd >= 0 && fd < MAX_FD && fds[fd].on && !inside) ? &fds[fd] : NULL;
}

static void report(int fd, double closed, double close_s) {
    const char *dir = getenv("HDFOR_TRACE_DIR");
    const char *rank = getenv("OMPI_COMM_WORLD_RANK");
    char host[64] = "", name[1024], line[2048];
    stats_t *s = &fds[fd];
    const char *base = strrchr(s->path, '/');
    int out;

    if (!rank) rank = getenv("SLURM_PROCID");
    if (!rank) rank = "-";
    if (!dir || !*dir) dir = ".";
    gethostname(host, sizeof(host) - 1);
    base = base ? base + 1 : s->path;
    snprintf(name, sizeof(name), "%s/trace-%s-%d.txt", dir, rank, (int)getpid());
    snprintf(line, sizeof(line),
             "%s %s %s %.6f %.6f %.6f %ld %lld %.6f %.6f %ld %ld %.6f %ld %.6f %ld %.6f %ld %.6f\n", rank, host, base,
             s->opened, closed, close_s, s->writes, s->bytes, s->write_s, s->write_max, s->small, s->reads, s->read_s,
             s->truncates, s->truncate_s, s->syncs, s->sync_s, s->locks, s->lock_s);
    inside = 1;
    out = (int)syscall(SYS_openat, AT_FDCWD, name, O_WRONLY | O_CREAT | O_APPEND, 0644);
    if (out >= 0) {
        if (syscall(SYS_write, out, line, strlen(line)) < 0) { /* nothing to do */ }
        syscall(SYS_close, out);
    }
    inside = 0;
}

#define REAL(type, name, args) \
    static type(*real_##name) args = NULL; \
    if (!real_##name) real_##name = (type(*) args)dlsym(RTLD_NEXT, #name)

int open(const char *path, int flags, ...) {
    mode_t mode = 0;
    int fd;
    REAL(int, open, (const char *, int, ...));
    if (flags & O_CREAT) { va_list a; va_start(a, flags); mode = (mode_t)va_arg(a, int); va_end(a); }
    fd = real_open(path, flags, mode);
    if (!inside) track(fd, path);
    return fd;
}

int open64(const char *path, int flags, ...) {
    mode_t mode = 0;
    int fd;
    REAL(int, open64, (const char *, int, ...));
    if (flags & O_CREAT) { va_list a; va_start(a, flags); mode = (mode_t)va_arg(a, int); va_end(a); }
    fd = real_open64(path, flags, mode);
    if (!inside) track(fd, path);
    return fd;
}

int openat(int dirfd, const char *path, int flags, ...) {
    mode_t mode = 0;
    int fd;
    REAL(int, openat, (int, const char *, int, ...));
    if (flags & O_CREAT) { va_list a; va_start(a, flags); mode = (mode_t)va_arg(a, int); va_end(a); }
    fd = real_openat(dirfd, path, flags, mode);
    if (!inside) track(fd, path);
    return fd;
}

int openat64(int dirfd, const char *path, int flags, ...) {
    mode_t mode = 0;
    int fd;
    REAL(int, openat64, (int, const char *, int, ...));
    if (flags & O_CREAT) { va_list a; va_start(a, flags); mode = (mode_t)va_arg(a, int); va_end(a); }
    fd = real_openat64(dirfd, path, flags, mode);
    if (!inside) track(fd, path);
    return fd;
}

int close(int fd) {
    stats_t *s = tracked(fd);
    double t0, t1;
    int r;
    REAL(int, close, (int));
    if (!s) return real_close(fd);
    t0 = now(CLOCK_MONOTONIC);
    r = real_close(fd);
    t1 = now(CLOCK_MONOTONIC);
    report(fd, now(CLOCK_REALTIME), t1 - t0);
    s->on = 0;
    return r;
}

#define TIMED_WRITE(call, n) \
    stats_t *s = tracked(fd); \
    double t0 = s ? now(CLOCK_MONOTONIC) : 0., dt; \
    ssize_t r = call; \
    if (s) { \
        dt = now(CLOCK_MONOTONIC) - t0; \
        s->writes++; s->write_s += dt; if (dt > s->write_max) s->write_max = dt; \
        if (r > 0) s->bytes += r; \
        if ((n) < SMALL) s->small++; \
    } \
    return r

ssize_t pwrite(int fd, const void *b, size_t n, off_t o) {
    REAL(ssize_t, pwrite, (int, const void *, size_t, off_t));
    TIMED_WRITE(real_pwrite(fd, b, n, o), n);
}

ssize_t pwrite64(int fd, const void *b, size_t n, off_t o) {
    REAL(ssize_t, pwrite64, (int, const void *, size_t, off_t));
    TIMED_WRITE(real_pwrite64(fd, b, n, o), n);
}

ssize_t write(int fd, const void *b, size_t n) {
    REAL(ssize_t, write, (int, const void *, size_t));
    TIMED_WRITE(real_write(fd, b, n), n);
}

static size_t total(const struct iovec *v, int c) {
    size_t n = 0;
    for (int i = 0; i < c; i++) n += v[i].iov_len;
    return n;
}

ssize_t pwritev(int fd, const struct iovec *v, int c, off_t o) {
    REAL(ssize_t, pwritev, (int, const struct iovec *, int, off_t));
    TIMED_WRITE(real_pwritev(fd, v, c, o), total(v, c));
}

ssize_t pwritev2(int fd, const struct iovec *v, int c, off_t o, int f) {
    REAL(ssize_t, pwritev2, (int, const struct iovec *, int, off_t, int));
    TIMED_WRITE(real_pwritev2(fd, v, c, o, f), total(v, c));
}

#define TIMED(call, field_n, field_s) \
    stats_t *s = tracked(fd); \
    double t0 = s ? now(CLOCK_MONOTONIC) : 0.; \
    __typeof__(call) r = call; \
    if (s) { s->field_n++; s->field_s += now(CLOCK_MONOTONIC) - t0; } \
    return r

ssize_t pread(int fd, void *b, size_t n, off_t o) {
    REAL(ssize_t, pread, (int, void *, size_t, off_t));
    TIMED(real_pread(fd, b, n, o), reads, read_s);
}

ssize_t pread64(int fd, void *b, size_t n, off_t o) {
    REAL(ssize_t, pread64, (int, void *, size_t, off_t));
    TIMED(real_pread64(fd, b, n, o), reads, read_s);
}

int ftruncate(int fd, off_t n) {
    REAL(int, ftruncate, (int, off_t));
    TIMED(real_ftruncate(fd, n), truncates, truncate_s);
}

int ftruncate64(int fd, off_t n) {
    REAL(int, ftruncate64, (int, off_t));
    TIMED(real_ftruncate64(fd, n), truncates, truncate_s);
}

int fsync(int fd) {
    REAL(int, fsync, (int));
    TIMED(real_fsync(fd), syncs, sync_s);
}

int fdatasync(int fd) {
    REAL(int, fdatasync, (int));
    TIMED(real_fdatasync(fd), syncs, sync_s);
}

int fcntl(int fd, int cmd, ...) {
    va_list a;
    void *arg;
    REAL(int, fcntl, (int, int, ...));
    va_start(a, cmd);
    arg = va_arg(a, void *);
    va_end(a);
    if (cmd == F_SETLK || cmd == F_SETLKW || cmd == F_GETLK) {
        TIMED(real_fcntl(fd, cmd, arg), locks, lock_s);
    }
    return real_fcntl(fd, cmd, arg);
}
