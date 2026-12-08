#define _GNU_SOURCE

#include "seki_wayland_transport.h"

#include <dirent.h>
#include <errno.h>
#include <fcntl.h>
#include <limits.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/mman.h>
#include <sys/socket.h>
#include <sys/stat.h>
#include <unistd.h>

extern int seki_keymap_snapshot(const char *path);

#define KEYMAP_LIMIT (4 * 1024 * 1024)
#define KEYMAP_CHUNK_SIZE 16384

static int g_failures = 0;

#define CHECK(cond, msg)                                                       \
    do {                                                                       \
        if (!(cond)) {                                                         \
            fprintf(stderr, "FAIL %s:%d: %s\n", __FILE__, __LINE__, (msg));    \
            ++g_failures;                                                      \
            return;                                                            \
        }                                                                      \
    } while (0)

#define CHECK_EQ_INT(expected, actual, msg)                                    \
    do {                                                                       \
        long long _e = (long long)(expected);                                  \
        long long _a = (long long)(actual);                                    \
        if (_e != _a) {                                                        \
            fprintf(stderr,                                                    \
                    "FAIL %s:%d: %s (expected %lld, got %lld)\n",              \
                    __FILE__, __LINE__, (msg), _e, _a);                        \
            ++g_failures;                                                      \
            return;                                                            \
        }                                                                      \
    } while (0)

static int count_open_fds(void)
{
    DIR *dir = opendir("/proc/self/fd");
    if (dir == NULL) {
        perror("opendir(/proc/self/fd)");
        exit(2);
    }
    int count = 0;
    struct dirent *entry;
    while ((entry = readdir(dir)) != NULL) {
        if (strcmp(entry->d_name, ".") == 0 || strcmp(entry->d_name, "..") == 0) {
            continue;
        }
        ++count;
    }
    closedir(dir);
    return count;
}

typedef void (*test_fn)(const char *tmpdir);

static void run_test(const char *name, test_fn fn, const char *tmpdir)
{
    int before_failures = g_failures;
    int before_fds = count_open_fds();
    fn(tmpdir);
    int after_fds = count_open_fds();
    if (before_fds != after_fds) {
        fprintf(stderr,
                "FAIL %s: descriptor leak detected (before=%d, after=%d)\n",
                name, before_fds, after_fds);
        ++g_failures;
    }
    if (g_failures == before_failures) {
        printf("PASS %s\n", name);
    }
}

static void write_all(int fd, const unsigned char *data, size_t len)
{
    size_t offset = 0;
    while (offset < len) {
        ssize_t n = write(fd, data + offset, len - offset);
        if (n < 0 && errno == EINTR) {
            continue;
        }
        if (n <= 0) {
            perror("write_all");
            exit(2);
        }
        offset += (size_t)n;
    }
}

static void write_file_bytes(const char *path, const unsigned char *data, size_t len)
{
    int fd = open(path, O_WRONLY | O_CREAT | O_TRUNC | O_CLOEXEC, 0600);
    if (fd < 0) {
        perror("open write_file_bytes");
        exit(2);
    }
    write_all(fd, data, len);
    close(fd);
}

static unsigned char *read_all_fd(int fd, size_t *out_len)
{
    struct stat st;
    if (fstat(fd, &st) != 0) {
        perror("fstat");
        exit(2);
    }
    size_t total = (size_t)st.st_size;
    unsigned char *buf = malloc(total > 0 ? total : 1);
    if (buf == NULL) {
        perror("malloc");
        exit(2);
    }
    size_t offset = 0;
    while (offset < total) {
        ssize_t n = read(fd, buf + offset, total - offset);
        if (n < 0 && errno == EINTR) {
            continue;
        }
        if (n <= 0) {
            perror("read_all_fd");
            free(buf);
            exit(2);
        }
        offset += (size_t)n;
    }
    *out_len = total;
    return buf;
}

static void assert_cloexec_set(int fd)
{
    int flags = fcntl(fd, F_GETFD);
    CHECK(flags >= 0, "fcntl(F_GETFD) failed");
    CHECK((flags & FD_CLOEXEC) != 0, "FD_CLOEXEC not set on descriptor");
}

/* ---- Transport tests ---- */

static void test_transport_invalid_args(const char *tmpdir)
{
    (void)tmpdir;
    int sv[2];
    CHECK_EQ_INT(0, socketpair(AF_UNIX, SOCK_STREAM | SOCK_CLOEXEC, 0, sv), "socketpair");

    int p[2];
    CHECK_EQ_INT(0, pipe2(p, O_CLOEXEC), "pipe2");

    int err = 0;
    uint8_t byte = 0x42;

    /* Empty payload with FDs must fail with EINVAL */
    ssize_t sent = seki_send_message(sv[0], &byte, 0, &p[0], 1, &err);
    CHECK_EQ_INT(-1, sent, "empty payload with fd rejected");
    CHECK_EQ_INT(EINVAL, err, "EINVAL for empty payload with fd");

    /* Overflowing fd_count in send */
    err = 0;
    sent = seki_send_message(sv[0], &byte, 1, &p[0], SIZE_MAX, &err);
    CHECK_EQ_INT(-1, sent, "overflowing send fd_count rejected");
    CHECK_EQ_INT(EINVAL, err, "EINVAL for overflowing send fd_count");

    /* Bad socket fd in send */
    err = 0;
    sent = seki_send_message(-1, &byte, 1, NULL, 0, &err);
    CHECK_EQ_INT(-1, sent, "bad socket fd rejected in send");
    CHECK_EQ_INT(EBADF, err, "EBADF for bad socket fd in send");

    uint8_t buf[16];
    int recv_fds[4];
    ssize_t rbytes = -1;
    size_t rfds = 99;

    /* Zero byte_capacity */
    int status = seki_receive_message(sv[1], buf, 0, recv_fds, 4, &rbytes, &rfds, &err);
    CHECK_EQ_INT(SEKI_RECV_SYSCALL_ERROR, status, "zero byte_capacity rejected");
    CHECK_EQ_INT(EINVAL, err, "EINVAL for zero byte_capacity");
    CHECK_EQ_INT(0, rbytes, "rbytes reset");
    CHECK_EQ_INT(0, rfds, "rfds reset");

    /* Zero fd_capacity */
    status = seki_receive_message(sv[1], buf, sizeof(buf), recv_fds, 0, &rbytes, &rfds, &err);
    CHECK_EQ_INT(SEKI_RECV_SYSCALL_ERROR, status, "zero fd_capacity rejected");
    CHECK_EQ_INT(EINVAL, err, "EINVAL for zero fd_capacity");

    /* Overflowing fd_capacity */
    status = seki_receive_message(sv[1], buf, sizeof(buf), recv_fds, SIZE_MAX, &rbytes, &rfds, &err);
    CHECK_EQ_INT(SEKI_RECV_SYSCALL_ERROR, status, "overflowing fd_capacity rejected");
    CHECK_EQ_INT(EINVAL, err, "EINVAL for overflowing fd_capacity");

    /* Bad socket fd in receive */
    status = seki_receive_message(-1, buf, sizeof(buf), recv_fds, 4, &rbytes, &rfds, &err);
    CHECK_EQ_INT(SEKI_RECV_SYSCALL_ERROR, status, "bad socket fd rejected in receive");
    CHECK_EQ_INT(EBADF, err, "EBADF for bad socket fd in receive");

    close(p[0]);
    close(p[1]);
    close(sv[0]);
    close(sv[1]);
}

static void test_transport_bytes_and_fds_cloexec(const char *tmpdir)
{
    (void)tmpdir;
    int sv[2];
    CHECK_EQ_INT(0, socketpair(AF_UNIX, SOCK_STREAM | SOCK_CLOEXEC, 0, sv), "socketpair");

    int p1[2], p2[2];
    CHECK_EQ_INT(0, pipe2(p1, 0), "pipe2 p1 without cloexec");
    CHECK_EQ_INT(0, pipe2(p2, 0), "pipe2 p2 without cloexec");

    const uint8_t m1 = 0x11;
    const uint8_t m2 = 0x22;
    write_all(p1[1], &m1, 1);
    write_all(p2[1], &m2, 1);

    const uint8_t payload[4] = {0xde, 0xad, 0xbe, 0xef};
    int send_fds[2] = {p1[0], p2[0]};
    int err = 0;

    ssize_t sent = seki_send_message(sv[0], payload, sizeof(payload), send_fds, 2, &err);
    CHECK_EQ_INT((ssize_t)sizeof(payload), sent, "sent payload with 2 fds");

    uint8_t rbuf[16];
    int rfds[8];
    ssize_t rbytes = 0;
    size_t rfd_count = 0;

    int status = seki_receive_message(sv[1], rbuf, sizeof(rbuf), rfds, 8, &rbytes, &rfd_count, &err);
    CHECK_EQ_INT(SEKI_RECV_OK, status, "receive status ok");
    CHECK_EQ_INT((ssize_t)sizeof(payload), rbytes, "received byte count");
    CHECK_EQ_INT(0, memcmp(payload, rbuf, sizeof(payload)), "received payload matches");
    CHECK_EQ_INT(2, rfd_count, "received 2 fds");

    assert_cloexec_set(rfds[0]);
    assert_cloexec_set(rfds[1]);

    uint8_t b1 = 0, b2 = 0;
    CHECK_EQ_INT(1, read(rfds[0], &b1, 1), "read from first received fd");
    CHECK_EQ_INT(1, read(rfds[1], &b2, 1), "read from second received fd");
    CHECK_EQ_INT(m1, b1, "first fd byte matches");
    CHECK_EQ_INT(m2, b2, "second fd byte matches");

    close(rfds[0]);
    close(rfds[1]);
    close(p1[0]);
    close(p1[1]);
    close(p2[0]);
    close(p2[1]);
    close(sv[0]);
    close(sv[1]);
}

static void test_transport_too_many_fds(const char *tmpdir)
{
    (void)tmpdir;
    int sv[2];
    CHECK_EQ_INT(0, socketpair(AF_UNIX, SOCK_STREAM | SOCK_CLOEXEC, 0, sv), "socketpair");

    int p[2];
    CHECK_EQ_INT(0, pipe2(p, O_CLOEXEC), "pipe2");

    /*
     * On 64-bit Linux, CMSG_SPACE(1 * sizeof(int)) rounds up to 24 bytes,
     * which holds 2 ints without triggering MSG_CTRUNC, exercising the
     * SEKI_RECV_TOO_MANY_FDS branch and verifying both FDs are closed.
     */
    const uint8_t payload[2] = {0xaa, 0xbb};
    int send_fds[2] = {p[0], p[0]};
    int err = 0;
    ssize_t sent = seki_send_message(sv[0], payload, sizeof(payload), send_fds, 2, &err);
    CHECK_EQ_INT(2, sent, "send 2 fds");

    uint8_t rbuf[16];
    int rfds[4];
    ssize_t rbytes = 0;
    size_t rfd_count = 99;
    int status = seki_receive_message(sv[1], rbuf, sizeof(rbuf), rfds, 1, &rbytes, &rfd_count, &err);
    if (CMSG_SPACE(sizeof(int)) >= CMSG_LEN(2 * sizeof(int))) {
        CHECK_EQ_INT(SEKI_RECV_TOO_MANY_FDS, status, "expected SEKI_RECV_TOO_MANY_FDS");
    } else {
        CHECK(status == SEKI_RECV_TOO_MANY_FDS || status == SEKI_RECV_CONTROL_TRUNCATED,
              "expected SEKI_RECV_TOO_MANY_FDS or SEKI_RECV_CONTROL_TRUNCATED");
    }
    CHECK_EQ_INT(0, rfd_count, "fd_count zeroed on TOO_MANY_FDS");

    /* Also test odd capacity 3 receiving 4 FDs */
    int send_fds4[4] = {p[0], p[0], p[0], p[0]};
    sent = seki_send_message(sv[0], payload, sizeof(payload), send_fds4, 4, &err);
    CHECK_EQ_INT(2, sent, "send 4 fds");

    rfd_count = 99;
    status = seki_receive_message(sv[1], rbuf, sizeof(rbuf), rfds, 3, &rbytes, &rfd_count, &err);
    if (CMSG_SPACE(3 * sizeof(int)) >= CMSG_LEN(4 * sizeof(int))) {
        CHECK_EQ_INT(SEKI_RECV_TOO_MANY_FDS, status, "expected SEKI_RECV_TOO_MANY_FDS for 4 into 3");
    } else {
        CHECK(status == SEKI_RECV_TOO_MANY_FDS || status == SEKI_RECV_CONTROL_TRUNCATED,
              "expected TOO_MANY_FDS or CONTROL_TRUNCATED for 4 into 3");
    }
    CHECK_EQ_INT(0, rfd_count, "fd_count zeroed for 4 into 3");

    close(p[0]);
    close(p[1]);
    close(sv[0]);
    close(sv[1]);
}

static void test_transport_control_truncated(const char *tmpdir)
{
    (void)tmpdir;
    int sv[2];
    CHECK_EQ_INT(0, socketpair(AF_UNIX, SOCK_STREAM | SOCK_CLOEXEC, 0, sv), "socketpair");

    int p[2];
    CHECK_EQ_INT(0, pipe2(p, O_CLOEXEC), "pipe2");

    int send_fds[65];
    for (size_t i = 0; i < 65; ++i) {
        send_fds[i] = p[0];
    }

    const uint8_t payload[1] = {0x7f};
    int err = 0;
    ssize_t sent = seki_send_message(sv[0], payload, sizeof(payload), send_fds, 65, &err);
    CHECK_EQ_INT(1, sent, "send 65 fds");

    uint8_t rbuf[16];
    int rfds[64];
    ssize_t rbytes = 0;
    size_t rfd_count = 99;
    int status = seki_receive_message(sv[1], rbuf, sizeof(rbuf), rfds, 64, &rbytes, &rfd_count, &err);
    CHECK_EQ_INT(SEKI_RECV_CONTROL_TRUNCATED, status, "65 fds into capacity 64 triggers MSG_CTRUNC");
    CHECK_EQ_INT(0, rfd_count, "fd_count zeroed on MSG_CTRUNC");

    /* Also test 3 FDs into capacity 1 */
    sent = seki_send_message(sv[0], payload, sizeof(payload), send_fds, 3, &err);
    CHECK_EQ_INT(1, sent, "send 3 fds");
    rfd_count = 99;
    status = seki_receive_message(sv[1], rbuf, sizeof(rbuf), rfds, 1, &rbytes, &rfd_count, &err);
    CHECK_EQ_INT(SEKI_RECV_CONTROL_TRUNCATED, status, "3 fds into capacity 1 triggers MSG_CTRUNC");
    CHECK_EQ_INT(0, rfd_count, "fd_count zeroed on 3 into 1 MSG_CTRUNC");

    close(p[0]);
    close(p[1]);
    close(sv[0]);
    close(sv[1]);
}

static void test_transport_unsupported_control(const char *tmpdir)
{
    (void)tmpdir;
    int sv[2];
    CHECK_EQ_INT(0, socketpair(AF_UNIX, SOCK_STREAM | SOCK_CLOEXEC, 0, sv), "socketpair");

    int one = 1;
    CHECK_EQ_INT(0, setsockopt(sv[1], SOL_SOCKET, SO_PASSCRED, &one, sizeof(one)), "enable SO_PASSCRED");

    const uint8_t payload[4] = {1, 2, 3, 4};
    int err = 0;

    /* Bytes only with SCM_CREDENTIALS */
    ssize_t sent = seki_send_message(sv[0], payload, sizeof(payload), NULL, 0, &err);
    CHECK_EQ_INT(4, sent, "send bytes with SO_PASSCRED receiver");

    uint8_t rbuf[16];
    int rfds[16];
    ssize_t rbytes = 0;
    size_t rfd_count = 99;
    int status = seki_receive_message(sv[1], rbuf, sizeof(rbuf), rfds, 16, &rbytes, &rfd_count, &err);
    CHECK_EQ_INT(SEKI_RECV_UNSUPPORTED_CONTROL, status, "SO_PASSCRED triggers SEKI_RECV_UNSUPPORTED_CONTROL");
    CHECK_EQ_INT(0, rfd_count, "fd_count zeroed on unsupported control");

    /* Bytes + FDs with SCM_CREDENTIALS: attached FDs must be closed without leak */
    int p[2];
    CHECK_EQ_INT(0, pipe2(p, O_CLOEXEC), "pipe2");
    int send_fds[2] = {p[0], p[1]};
    sent = seki_send_message(sv[0], payload, sizeof(payload), send_fds, 2, &err);
    CHECK_EQ_INT(4, sent, "send bytes+fds with SO_PASSCRED receiver");

    rfd_count = 99;
    status = seki_receive_message(sv[1], rbuf, sizeof(rbuf), rfds, 16, &rbytes, &rfd_count, &err);
    CHECK_EQ_INT(SEKI_RECV_UNSUPPORTED_CONTROL, status, "SO_PASSCRED + SCM_RIGHTS returns UNSUPPORTED_CONTROL");
    CHECK_EQ_INT(0, rfd_count, "attached fds closed when unsupported control present");

    close(p[0]);
    close(p[1]);
    close(sv[0]);
    close(sv[1]);
}

static void test_transport_data_truncated(const char *tmpdir)
{
    (void)tmpdir;
    int sv[2];
    CHECK_EQ_INT(0, socketpair(AF_UNIX, SOCK_SEQPACKET | SOCK_CLOEXEC, 0, sv), "seqpacket socketpair");

    int p[2];
    CHECK_EQ_INT(0, pipe2(p, O_CLOEXEC), "pipe2");

    const uint8_t payload[8] = {1, 2, 3, 4, 5, 6, 7, 8};
    int err = 0;
    ssize_t sent = seki_send_message(sv[0], payload, sizeof(payload), &p[0], 1, &err);
    CHECK_EQ_INT(8, sent, "send 8-byte seqpacket with fd");

    uint8_t rbuf[4];
    int rfds[4];
    ssize_t rbytes = 0;
    size_t rfd_count = 99;
    int status = seki_receive_message(sv[1], rbuf, sizeof(rbuf), rfds, 4, &rbytes, &rfd_count, &err);
    CHECK_EQ_INT(SEKI_RECV_DATA_TRUNCATED, status, "small buffer triggers SEKI_RECV_DATA_TRUNCATED");
    CHECK_EQ_INT(0, rfd_count, "attached fd closed on DATA_TRUNCATED");

    close(p[0]);
    close(p[1]);
    close(sv[0]);
    close(sv[1]);
}

/* ---- Keymap tests ---- */

static void test_keymap_valid_seals_and_cloexec(const char *tmpdir)
{
    char path[PATH_MAX];
    snprintf(path, sizeof(path), "%s/valid.xkb", tmpdir);
    const unsigned char content[] = "xkb_keymap { /* \xc3\xa9 \xe3\x81\x82 \xf0\x9f\x98\x80 */ };";
    size_t content_len = sizeof(content) - 1;
    write_file_bytes(path, content, content_len);

    int fd = seki_keymap_snapshot(path);
    CHECK(fd >= 0, "valid keymap accepted");
    assert_cloexec_set(fd);

    int seals = fcntl(fd, F_GET_SEALS);
    int expected_seals = F_SEAL_WRITE | F_SEAL_SHRINK | F_SEAL_GROW | F_SEAL_SEAL;
    CHECK(seals >= 0, "fcntl(F_GET_SEALS) succeeded");
    CHECK_EQ_INT(expected_seals, seals & expected_seals, "all expected memfd seals applied");

    CHECK_EQ_INT(0, lseek(fd, 0, SEEK_CUR), "offset reset to 0");

    /* Mutating source must not affect snapshot */
    const unsigned char mutated[] = "mutated";
    write_file_bytes(path, mutated, sizeof(mutated) - 1);

    /* Snapshot must reject writes */
    ssize_t wn = write(fd, "x", 1);
    CHECK_EQ_INT(-1, wn, "sealed snapshot rejects writes");

    size_t snap_len = 0;
    unsigned char *snap = read_all_fd(fd, &snap_len);
    CHECK_EQ_INT((long long)(content_len + 1), (long long)snap_len, "snapshot appends NUL");
    CHECK_EQ_INT(0, memcmp(snap, content, content_len), "snapshot bytes match original");
    CHECK_EQ_INT(0, snap[content_len], "snapshot ends with NUL");

    free(snap);
    close(fd);
    unlink(path);
}

static void test_keymap_nul_and_size_boundaries(const char *tmpdir)
{
    char path[PATH_MAX];
    snprintf(path, sizeof(path), "%s/boundary.xkb", tmpdir);

    /* Single NUL byte */
    const unsigned char single_nul[1] = {0};
    write_file_bytes(path, single_nul, 1);
    int fd = seki_keymap_snapshot(path);
    CHECK(fd >= 0, "single NUL byte accepted");
    size_t snap_len = 0;
    unsigned char *snap = read_all_fd(fd, &snap_len);
    CHECK_EQ_INT(1, snap_len, "single NUL snapshot length is 1");
    CHECK_EQ_INT(0, snap[0], "single NUL snapshot byte is 0");
    free(snap);
    close(fd);

    /* Double NUL rejected */
    const unsigned char double_nul[2] = {0, 0};
    write_file_bytes(path, double_nul, 2);
    CHECK_EQ_INT(-1, seki_keymap_snapshot(path), "double NUL rejected");

    /* Embedded NUL rejected */
    const unsigned char embedded_nul[3] = {'a', 0, 'b'};
    write_file_bytes(path, embedded_nul, 3);
    CHECK_EQ_INT(-1, seki_keymap_snapshot(path), "embedded NUL rejected");

    /* Trailing NUL at exact 4 MiB limit */
    unsigned char *limit_buf = malloc(KEYMAP_LIMIT + 1);
    CHECK(limit_buf != NULL, "malloc 4 MiB + 1");
    memset(limit_buf, 'A', KEYMAP_LIMIT + 1);
    limit_buf[KEYMAP_LIMIT - 1] = '\0';
    write_file_bytes(path, limit_buf, KEYMAP_LIMIT);
    fd = seki_keymap_snapshot(path);
    CHECK(fd >= 0, "4 MiB with trailing NUL accepted");
    snap = read_all_fd(fd, &snap_len);
    CHECK_EQ_INT(KEYMAP_LIMIT, snap_len, "4 MiB with trailing NUL keeps exact 4 MiB size");
    CHECK_EQ_INT(0, snap[KEYMAP_LIMIT - 1], "4 MiB snapshot ends with NUL");
    free(snap);
    close(fd);

    /* Exact 4 MiB without trailing NUL gets one appended */
    limit_buf[KEYMAP_LIMIT - 1] = 'A';
    write_file_bytes(path, limit_buf, KEYMAP_LIMIT);
    fd = seki_keymap_snapshot(path);
    CHECK(fd >= 0, "4 MiB without trailing NUL accepted");
    snap = read_all_fd(fd, &snap_len);
    CHECK_EQ_INT(KEYMAP_LIMIT + 1, snap_len, "4 MiB without NUL appends NUL");
    CHECK_EQ_INT(0, snap[KEYMAP_LIMIT], "4 MiB + 1 snapshot ends with NUL");
    free(snap);
    close(fd);

    /* 4 MiB + 1 ending with NUL rejected */
    limit_buf[KEYMAP_LIMIT] = '\0';
    write_file_bytes(path, limit_buf, KEYMAP_LIMIT + 1);
    CHECK_EQ_INT(-1, seki_keymap_snapshot(path), "4 MiB + 1 with trailing NUL rejected");

    free(limit_buf);
    unlink(path);
}

static void test_keymap_non_regular_and_symlinks(const char *tmpdir)
{
    char regular[PATH_MAX], fifo[PATH_MAX], subdir[PATH_MAX];
    char sym_reg[PATH_MAX], sym_fifo[PATH_MAX], sym_dir[PATH_MAX], sym_dev[PATH_MAX], sym_dangling[PATH_MAX];
    char missing[PATH_MAX];

    snprintf(regular, sizeof(regular), "%s/reg.xkb", tmpdir);
    snprintf(fifo, sizeof(fifo), "%s/pipe.fifo", tmpdir);
    snprintf(subdir, sizeof(subdir), "%s/subdir", tmpdir);
    snprintf(sym_reg, sizeof(sym_reg), "%s/sym-reg", tmpdir);
    snprintf(sym_fifo, sizeof(sym_fifo), "%s/sym-fifo", tmpdir);
    snprintf(sym_dir, sizeof(sym_dir), "%s/sym-dir", tmpdir);
    snprintf(sym_dev, sizeof(sym_dev), "%s/sym-dev", tmpdir);
    snprintf(sym_dangling, sizeof(sym_dangling), "%s/sym-dangling", tmpdir);
    snprintf(missing, sizeof(missing), "%s/does-not-exist", tmpdir);

    const unsigned char content[] = "ok";
    write_file_bytes(regular, content, 2);
    CHECK_EQ_INT(0, mkfifo(fifo, 0600), "mkfifo");
    CHECK_EQ_INT(0, mkdir(subdir, 0700), "mkdir");
    CHECK_EQ_INT(0, symlink(regular, sym_reg), "symlink regular");
    CHECK_EQ_INT(0, symlink(fifo, sym_fifo), "symlink fifo");
    CHECK_EQ_INT(0, symlink(subdir, sym_dir), "symlink dir");
    CHECK_EQ_INT(0, symlink("/dev/null", sym_dev), "symlink /dev/null");
    CHECK_EQ_INT(0, symlink(missing, sym_dangling), "symlink dangling");

    CHECK_EQ_INT(-1, seki_keymap_snapshot(missing), "missing file rejected");
    CHECK_EQ_INT(-1, seki_keymap_snapshot(subdir), "directory rejected");
    CHECK_EQ_INT(-1, seki_keymap_snapshot(fifo), "FIFO rejected");
    CHECK_EQ_INT(-1, seki_keymap_snapshot(sym_fifo), "symlink to FIFO rejected");
    CHECK_EQ_INT(-1, seki_keymap_snapshot(sym_dir), "symlink to directory rejected");
    CHECK_EQ_INT(-1, seki_keymap_snapshot(sym_dev), "symlink to /dev/null rejected");
    CHECK_EQ_INT(-1, seki_keymap_snapshot(sym_dangling), "dangling symlink rejected");

    int fd = seki_keymap_snapshot(sym_reg);
    CHECK(fd >= 0, "symlink to valid regular file accepted");
    close(fd);

    unlink(sym_dangling);
    unlink(sym_dev);
    unlink(sym_dir);
    unlink(sym_fifo);
    unlink(sym_reg);
    rmdir(subdir);
    unlink(fifo);
    unlink(regular);
}

static void test_keymap_utf8_overlong_and_surrogates(const char *tmpdir)
{
    char path[PATH_MAX];
    snprintf(path, sizeof(path), "%s/utf8.xkb", tmpdir);

    const struct {
        const unsigned char bytes[4];
        size_t len;
        int expect_valid;
        const char *label;
    } cases[] = {
        /* Overlong 2-byte */
        {{0xc0, 0x80}, 2, 0, "overlong 2-byte NUL"},
        {{0xc1, 0xbf}, 2, 0, "overlong 2-byte 0x7f"},
        /* Overlong 3-byte */
        {{0xe0, 0x80, 0x80}, 3, 0, "overlong 3-byte min"},
        {{0xe0, 0x9f, 0xbf}, 3, 0, "overlong 3-byte max"},
        /* Overlong 4-byte */
        {{0xf0, 0x80, 0x80, 0x80}, 4, 0, "overlong 4-byte min"},
        {{0xf0, 0x8f, 0xbf, 0xbf}, 4, 0, "overlong 4-byte max"},
        /* Valid boundaries */
        {{0xc2, 0x80}, 2, 1, "valid U+0080"},
        {{0xdf, 0xbf}, 2, 1, "valid U+07FF"},
        {{0xe0, 0xa0, 0x80}, 3, 1, "valid U+0800"},
        {{0xed, 0x9f, 0xbf}, 3, 1, "valid U+D7FF"},
        {{0xee, 0x80, 0x80}, 3, 1, "valid U+E000"},
        {{0xef, 0xbf, 0xbf}, 3, 1, "valid U+FFFF"},
        {{0xf0, 0x90, 0x80, 0x80}, 4, 1, "valid U+10000"},
        {{0xf4, 0x8f, 0xbf, 0xbf}, 4, 1, "valid U+10FFFF"},
        /* Above U+10FFFF and invalid leads */
        {{0xf4, 0x90, 0x80, 0x80}, 4, 0, "invalid U+110000"},
        {{0xf5, 0x80, 0x80, 0x80}, 4, 0, "invalid lead 0xF5"},
        {{0x80}, 1, 0, "stray continuation 0x80"},
        {{0xbf}, 1, 0, "stray continuation 0xBF"},
        {{0xff}, 1, 0, "invalid byte 0xFF"},
        /* Truncated sequences */
        {{0xc2}, 1, 0, "truncated 2-byte"},
        {{0xe0, 0xa0}, 2, 0, "truncated 3-byte"},
        {{0xf0, 0x90, 0x80}, 3, 0, "truncated 4-byte"},
    };

    for (size_t i = 0; i < sizeof(cases) / sizeof(cases[0]); ++i) {
        write_file_bytes(path, cases[i].bytes, cases[i].len);
        int fd = seki_keymap_snapshot(path);
        if (cases[i].expect_valid) {
            CHECK(fd >= 0, cases[i].label);
            close(fd);
        } else {
            if (fd >= 0) {
                close(fd);
            }
            CHECK_EQ_INT(-1, fd, cases[i].label);
        }
    }

    /* Full surrogate range U+D800..U+DFFF (all 2048 codepoints) */
    for (uint32_t cp = 0xd800; cp <= 0xdfff; ++cp) {
        unsigned char seq[3];
        seq[0] = (unsigned char)(0xe0 | (cp >> 12));
        seq[1] = (unsigned char)(0x80 | ((cp >> 6) & 0x3f));
        seq[2] = (unsigned char)(0x80 | (cp & 0x3f));
        write_file_bytes(path, seq, 3);
        int fd = seki_keymap_snapshot(path);
        if (fd >= 0) {
            close(fd);
            fprintf(stderr, "FAIL surrogate U+%04X was accepted\n", cp);
            ++g_failures;
            unlink(path);
            return;
        }
    }

    unlink(path);
}

static void test_keymap_chunk_boundary_splits(const char *tmpdir)
{
    char path[PATH_MAX];
    snprintf(path, sizeof(path), "%s/chunk.xkb", tmpdir);

    const struct {
        const unsigned char seq[4];
        size_t len;
        int expect_valid;
        const char *label;
    } sequences[] = {
        /* Valid 2-, 3-, 4-byte sequences */
        {{0xc3, 0xa9}, 2, 1, "valid 2-byte split across 16 KiB"},
        {{0xe3, 0x81, 0x82}, 3, 1, "valid 3-byte split across 16 KiB"},
        {{0xf0, 0x9f, 0x98, 0x80}, 4, 1, "valid 4-byte split across 16 KiB"},
        /* Invalid sequences split across 16 KiB */
        {{0xe0, 0x80, 0x80}, 3, 0, "overlong 3-byte split across 16 KiB"},
        {{0xf0, 0x80, 0x80, 0x80}, 4, 0, "overlong 4-byte split across 16 KiB"},
        {{0xed, 0xa0, 0x80}, 3, 0, "surrogate U+D800 split across 16 KiB"},
        {{0xed, 0xbf, 0xbf}, 3, 0, "surrogate U+DFFF split across 16 KiB"},
        {{0xf4, 0x90, 0x80, 0x80}, 4, 0, "above U+10FFFF split across 16 KiB"},
        {{0xc3, 0x20}, 2, 0, "bad continuation 2-byte split across 16 KiB"},
        {{0xe3, 0x81, 0x20}, 3, 0, "bad continuation 3-byte split across 16 KiB"},
        {{0xf0, 0x9f, 0x98, 0x20}, 4, 0, "bad continuation 4-byte split across 16 KiB"},
    };

    const size_t suffix_len = 32;
    unsigned char *buf = malloc(KEYMAP_CHUNK_SIZE + 64);
    CHECK(buf != NULL, "malloc chunk buffer");

    for (size_t s = 0; s < sizeof(sequences) / sizeof(sequences[0]); ++s) {
        size_t seq_len = sequences[s].len;
        /* Split at every possible offset across the 16384-byte buffer boundary */
        for (size_t before_boundary = 1; before_boundary < seq_len; ++before_boundary) {
            size_t prefix_len = KEYMAP_CHUNK_SIZE - before_boundary;
            size_t total_len = prefix_len + seq_len + suffix_len;
            memset(buf, 'a', prefix_len);
            memcpy(buf + prefix_len, sequences[s].seq, seq_len);
            memset(buf + prefix_len + seq_len, 'z', suffix_len);

            write_file_bytes(path, buf, total_len);
            int fd = seki_keymap_snapshot(path);
            if (sequences[s].expect_valid) {
                if (fd < 0) {
                    fprintf(stderr, "FAIL %s (before_boundary=%zu) rejected\n",
                            sequences[s].label, before_boundary);
                    ++g_failures;
                    free(buf);
                    unlink(path);
                    return;
                }
                size_t snap_len = 0;
                unsigned char *snap = read_all_fd(fd, &snap_len);
                int ok = (snap_len == total_len + 1) &&
                         (memcmp(snap, buf, total_len) == 0) &&
                         (snap[total_len] == 0);
                free(snap);
                close(fd);
                CHECK(ok, "chunk-split valid snapshot contents match");
            } else {
                if (fd >= 0) {
                    close(fd);
                    fprintf(stderr, "FAIL %s (before_boundary=%zu) accepted\n",
                            sequences[s].label, before_boundary);
                    ++g_failures;
                    free(buf);
                    unlink(path);
                    return;
                }
            }
        }
    }

    /* Truncated multi-byte sequence ending right at 16 KiB boundary */
    memset(buf, 'a', KEYMAP_CHUNK_SIZE - 1);
    buf[KEYMAP_CHUNK_SIZE - 1] = 0xc3;
    write_file_bytes(path, buf, KEYMAP_CHUNK_SIZE);
    CHECK_EQ_INT(-1, seki_keymap_snapshot(path), "truncated 2-byte at exact 16 KiB rejected");

    free(buf);
    unlink(path);
}

int main(void)
{
    char tmpdir[] = "/tmp/seki-cbits-test-XXXXXX";
    if (mkdtemp(tmpdir) == NULL) {
        perror("mkdtemp");
        return 2;
    }

    run_test("transport_invalid_args", test_transport_invalid_args, tmpdir);
    run_test("transport_bytes_and_fds_cloexec", test_transport_bytes_and_fds_cloexec, tmpdir);
    run_test("transport_too_many_fds", test_transport_too_many_fds, tmpdir);
    run_test("transport_control_truncated", test_transport_control_truncated, tmpdir);
    run_test("transport_unsupported_control", test_transport_unsupported_control, tmpdir);
    run_test("transport_data_truncated", test_transport_data_truncated, tmpdir);

    run_test("keymap_valid_seals_and_cloexec", test_keymap_valid_seals_and_cloexec, tmpdir);
    run_test("keymap_nul_and_size_boundaries", test_keymap_nul_and_size_boundaries, tmpdir);
    run_test("keymap_non_regular_and_symlinks", test_keymap_non_regular_and_symlinks, tmpdir);
    run_test("keymap_utf8_overlong_and_surrogates", test_keymap_utf8_overlong_and_surrogates, tmpdir);
    run_test("keymap_chunk_boundary_splits", test_keymap_chunk_boundary_splits, tmpdir);

    rmdir(tmpdir);

    if (g_failures != 0) {
        fprintf(stderr, "cbits test harness: %d failure(s)\n", g_failures);
        return 1;
    }
    printf("cbits test harness: all tests passed under ASan/UBSan\n");
    return 0;
}
