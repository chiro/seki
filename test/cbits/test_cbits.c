#define _GNU_SOURCE

#include "seki_wayland_transport.h"

#include <dirent.h>
#include <errno.h>
#include <fcntl.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/socket.h>
#include <unistd.h>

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

typedef void (*test_fn)(void);

static void run_test(const char *name, test_fn fn)
{
    int before_failures = g_failures;
    int before_fds = count_open_fds();
    fn();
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

static void assert_cloexec_set(int fd)
{
    int flags = fcntl(fd, F_GETFD);
    CHECK(flags >= 0, "fcntl(F_GETFD) failed");
    CHECK((flags & FD_CLOEXEC) != 0, "FD_CLOEXEC not set on descriptor");
}

/* ---- Transport tests ---- */

static void test_transport_invalid_args(void)
{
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

    /* Overflowing fd_count in send (both SIZE_MAX and exact CMSG_SPACE wraparound boundary) */
    err = 0;
    sent = seki_send_message(sv[0], &byte, 1, &p[0], SIZE_MAX, &err);
    CHECK_EQ_INT(-1, sent, "overflowing send fd_count rejected");
    CHECK_EQ_INT(EINVAL, err, "EINVAL for overflowing send fd_count");

    err = 0;
    size_t wrap_boundary = (SIZE_MAX - CMSG_SPACE(0)) / sizeof(int);
    sent = seki_send_message(sv[0], &byte, 1, &p[0], wrap_boundary, &err);
    CHECK_EQ_INT(-1, sent, "CMSG_SPACE wraparound boundary send fd_count rejected");
    CHECK_EQ_INT(EINVAL, err, "EINVAL for CMSG_SPACE wraparound boundary send fd_count");

    /* NULL fds with non-zero fd_count */
    err = 0;
    sent = seki_send_message(sv[0], &byte, 1, NULL, 1, &err);
    CHECK_EQ_INT(-1, sent, "NULL fds with non-zero fd_count rejected");
    CHECK_EQ_INT(EINVAL, err, "EINVAL for NULL fds with non-zero fd_count");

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

    /* Overflowing fd_capacity (both SIZE_MAX and exact CMSG_SPACE wraparound boundary) */
    status = seki_receive_message(sv[1], buf, sizeof(buf), recv_fds, SIZE_MAX, &rbytes, &rfds, &err);
    CHECK_EQ_INT(SEKI_RECV_SYSCALL_ERROR, status, "overflowing fd_capacity rejected");
    CHECK_EQ_INT(EINVAL, err, "EINVAL for overflowing fd_capacity");

    status = seki_receive_message(sv[1], buf, sizeof(buf), recv_fds, wrap_boundary, &rbytes, &rfds, &err);
    CHECK_EQ_INT(SEKI_RECV_SYSCALL_ERROR, status, "CMSG_SPACE wraparound boundary fd_capacity rejected");
    CHECK_EQ_INT(EINVAL, err, "EINVAL for CMSG_SPACE wraparound boundary fd_capacity");

    /* NULL bytes or fds in receive */
    status = seki_receive_message(sv[1], NULL, sizeof(buf), recv_fds, 4, &rbytes, &rfds, &err);
    CHECK_EQ_INT(SEKI_RECV_SYSCALL_ERROR, status, "NULL bytes rejected in receive");
    CHECK_EQ_INT(EINVAL, err, "EINVAL for NULL bytes in receive");

    status = seki_receive_message(sv[1], buf, sizeof(buf), NULL, 4, &rbytes, &rfds, &err);
    CHECK_EQ_INT(SEKI_RECV_SYSCALL_ERROR, status, "NULL fds rejected in receive");
    CHECK_EQ_INT(EINVAL, err, "EINVAL for NULL fds in receive");

    /* Bad socket fd in receive */
    status = seki_receive_message(-1, buf, sizeof(buf), recv_fds, 4, &rbytes, &rfds, &err);
    CHECK_EQ_INT(SEKI_RECV_SYSCALL_ERROR, status, "bad socket fd rejected in receive");
    CHECK_EQ_INT(EBADF, err, "EBADF for bad socket fd in receive");

    close(p[0]);
    close(p[1]);
    close(sv[0]);
    close(sv[1]);
}

static void test_transport_bytes_and_fds_cloexec(void)
{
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

static void test_transport_too_many_fds(void)
{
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

static void test_transport_control_truncated(void)
{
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

static void test_transport_unsupported_control(void)
{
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

static void test_transport_data_truncated(void)
{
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

int main(void)
{
    run_test("transport_invalid_args", test_transport_invalid_args);
    run_test("transport_bytes_and_fds_cloexec", test_transport_bytes_and_fds_cloexec);
    run_test("transport_too_many_fds", test_transport_too_many_fds);
    run_test("transport_control_truncated", test_transport_control_truncated);
    run_test("transport_unsupported_control", test_transport_unsupported_control);
    run_test("transport_data_truncated", test_transport_data_truncated);

    if (g_failures != 0) {
        fprintf(stderr, "cbits test harness: %d failure(s)\n", g_failures);
        return 1;
    }
    printf("cbits test harness: all tests passed under ASan/UBSan\n");
    return 0;
}
