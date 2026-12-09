#define _GNU_SOURCE

#include "seki_wayland_transport.h"

#include <errno.h>
#include <fcntl.h>
#include <stdarg.h>
#include <stddef.h>
#include <stdint.h>
#include <stdlib.h>
#include <string.h>
#include <sys/socket.h>
#include <unistd.h>

extern int nondet_int(void);
extern size_t nondet_size_t(void);
extern _Bool nondet_bool(void);

#define MAX_FD_CAPACITY 7
#define MAX_TRACKED_FDS 4
#define FD_BASE 100

static _Bool g_fd_open[MAX_TRACKED_FDS];
static _Bool g_fd_cloexec[MAX_TRACKED_FDS];
static size_t g_total_delivered;

static _Bool g_recvmsg_failed;
static _Bool g_had_ctrunc;
static _Bool g_had_trunc;
static _Bool g_had_unsupported;
static _Bool g_had_malformed;
static _Bool g_had_cloexec_fail;

static int fd_to_slot(int fd)
{
    if (fd >= FD_BASE && fd < FD_BASE + MAX_TRACKED_FDS) {
        return fd - FD_BASE;
    }
    return -1;
}

static void write_tracked_fd(unsigned char *dst)
{
    size_t slot = g_total_delivered++;
    int fd = FD_BASE + (int)slot;
    g_fd_open[slot] = 1;
    g_fd_cloexec[slot] = nondet_bool();
    memcpy(dst, &fd, sizeof(int));
}

static _Bool fill_slot_24(unsigned char *slot_ptr, size_t remaining)
{
    struct cmsghdr *hdr = (struct cmsghdr *)slot_ptr;
    int kind = nondet_int();
    __CPROVER_assume(kind >= 0 && kind <= 4);

    if (kind == 0) {
        unsigned char *data = CMSG_DATA(hdr);
        int n_fds = nondet_int();
        __CPROVER_assume(n_fds >= 0 && n_fds <= 2);
        hdr->cmsg_level = SOL_SOCKET;
        hdr->cmsg_type = SCM_RIGHTS;
        hdr->cmsg_len = CMSG_LEN((size_t)n_fds * sizeof(int));
        if (n_fds >= 1) {
            write_tracked_fd(data);
        }
        if (n_fds >= 2) {
            write_tracked_fd(data + sizeof(int));
        }
        return 1;
    } else if (kind == 1) {
        unsigned char *data = CMSG_DATA(hdr);
        hdr->cmsg_level = SOL_SOCKET;
        hdr->cmsg_type = SCM_RIGHTS;
        hdr->cmsg_len = CMSG_LEN(sizeof(int) + 1);
        write_tracked_fd(data);
        g_had_malformed = 1;
        return 1;
    } else if (kind == 2) {
        hdr->cmsg_level = SOL_SOCKET;
        hdr->cmsg_type = SCM_RIGHTS + 1;
        hdr->cmsg_len = CMSG_LEN(sizeof(int));
        g_had_unsupported = 1;
        return 1;
    } else if (kind == 3) {
        size_t bad_len = nondet_size_t();
        __CPROVER_assume(bad_len < CMSG_LEN(0));
        hdr->cmsg_level = SOL_SOCKET;
        hdr->cmsg_type = SCM_RIGHTS;
        hdr->cmsg_len = bad_len;
        g_had_malformed = 1;
        return 0;
    } else {
        size_t bad_len = nondet_size_t();
        __CPROVER_assume(bad_len > remaining);
        hdr->cmsg_level = SOL_SOCKET;
        hdr->cmsg_type = SCM_RIGHTS;
        hdr->cmsg_len = bad_len;
        g_had_malformed = 1;
        return 0;
    }
}

ssize_t recvmsg(int sockfd, struct msghdr *msg, int flags)
{
    (void)sockfd;
#ifdef MSG_CMSG_CLOEXEC
    __CPROVER_assert((flags & MSG_CMSG_CLOEXEC) != 0, "MSG_CMSG_CLOEXEC requested");
#else
    (void)flags;
#endif

    if (nondet_bool()) {
        g_recvmsg_failed = 1;
        errno = EAGAIN;
        return -1;
    }

    size_t buf_cap = msg->msg_controllen;
    unsigned char *buf = (unsigned char *)msg->msg_control;

    if (nondet_bool()) {
        msg->msg_controllen = 0;
    } else if (buf_cap == 24) {
        (void)fill_slot_24(buf, 24);
        msg->msg_controllen = 24;
    } else {
        __CPROVER_assert(buf_cap == 48, "multi-header scenario uses 48-byte control buffer");
        _Bool cont = fill_slot_24(buf, 48);
        if (cont && nondet_bool()) {
            struct cmsghdr *hdr0 = (struct cmsghdr *)buf;
            if (CMSG_ALIGN(hdr0->cmsg_len) == 24) {
                (void)fill_slot_24(buf + 24, 24);
                msg->msg_controllen = 48;
            } else {
                msg->msg_controllen = 24;
            }
        } else {
            msg->msg_controllen = 24;
        }
    }

    int mf = 0;
    if (nondet_bool()) {
        mf |= MSG_CTRUNC;
        g_had_ctrunc = 1;
    }
    if (nondet_bool()) {
        mf |= MSG_TRUNC;
        g_had_trunc = 1;
    }
    msg->msg_flags = mf;

    ssize_t received = (ssize_t)nondet_size_t();
    __CPROVER_assume(received >= 0 && (size_t)received <= msg->msg_iov[0].iov_len);
    return received;
}

int fcntl(int fd, int cmd, ...)
{
    int slot = fd_to_slot(fd);
    __CPROVER_assert(slot >= 0, "fcntl called on a delivered fd");
    __CPROVER_assert(g_fd_open[slot], "fcntl called on an open fd");

    if (nondet_bool()) {
        g_had_cloexec_fail = 1;
        errno = EBADF;
        return -1;
    }

    if (cmd == F_GETFD) {
        return g_fd_cloexec[slot] ? FD_CLOEXEC : 0;
    }
    if (cmd == F_SETFD) {
        va_list args;
        va_start(args, cmd);
        int arg = va_arg(args, int);
        va_end(args);
        g_fd_cloexec[slot] = ((arg & FD_CLOEXEC) != 0);
        return 0;
    }
    __CPROVER_assert(0, "unexpected fcntl command");
    return -1;
}

int close(int fd)
{
    int slot = fd_to_slot(fd);
    __CPROVER_assert(slot >= 0, "close called only on a delivered fd");
    __CPROVER_assert(g_fd_open[slot], "no double-close of any fd");
    g_fd_open[slot] = 0;
    return 0;
}

static void run_lifecycle_check(size_t fd_capacity)
{
    for (size_t i = 0; i < MAX_TRACKED_FDS; ++i) {
        g_fd_open[i] = 0;
        g_fd_cloexec[i] = 0;
    }
    g_total_delivered = 0;
    g_recvmsg_failed = 0;
    g_had_ctrunc = 0;
    g_had_trunc = 0;
    g_had_unsupported = 0;
    g_had_malformed = 0;
    g_had_cloexec_fail = 0;

    uint8_t byte_buf[4];
    int fd_buf[MAX_FD_CAPACITY];
    ssize_t byte_count = -1;
    size_t fd_count = 99;
    int err = 99;

    size_t byte_capacity = nondet_size_t();
    __CPROVER_assume(byte_capacity >= 1 && byte_capacity <= sizeof(byte_buf));

    int status = seki_receive_message(
        nondet_int(),
        byte_buf,
        byte_capacity,
        fd_buf,
        fd_capacity,
        &byte_count,
        &fd_count,
        &err);

    if (g_recvmsg_failed) {
        __CPROVER_assert(status == SEKI_RECV_SYSCALL_ERROR && err != 0,
                         "recvmsg failure reports SEKI_RECV_SYSCALL_ERROR with errno");
    }

    if (!g_recvmsg_failed && g_had_ctrunc) {
        __CPROVER_assert(status == SEKI_RECV_CONTROL_TRUNCATED,
                         "MSG_CTRUNC always yields SEKI_RECV_CONTROL_TRUNCATED");
    }

    if (status == SEKI_RECV_OK) {
        __CPROVER_assert(!g_had_ctrunc && !g_had_trunc && !g_had_unsupported &&
                             !g_had_malformed && !g_had_cloexec_fail,
                         "SEKI_RECV_OK only when no error condition occurred");
        __CPROVER_assert(fd_count == g_total_delivered && fd_count <= fd_capacity,
                         "all delivered fds returned in order within capacity");
        for (size_t i = 0; i < fd_count; ++i) {
            int expected_fd = FD_BASE + (int)i;
            __CPROVER_assert(fd_buf[i] == expected_fd, "fd order preserved");
            __CPROVER_assert(g_fd_open[i], "returned fd remains open");
            __CPROVER_assert(g_fd_cloexec[i], "returned fd has FD_CLOEXEC set");
        }
    } else {
        __CPROVER_assert(fd_count == 0, "fd_count zeroed on every error status");
        for (size_t i = 0; i < MAX_TRACKED_FDS; ++i) {
            __CPROVER_assert(!g_fd_open[i], "zero fd leaks on every error path");
        }
        if (status == SEKI_RECV_SYSCALL_ERROR || status == SEKI_RECV_CLOEXEC_FAILED) {
            __CPROVER_assert(err != 0, "syscall/cloexec error populates error_number");
        }
    }
}

void seki_receive_cap1_harness(void)
{
    /* CMSG_SPACE(1 * 4) == 24 (constant allocation size; holds 2 FDs to trigger TOO_MANY_FDS). */
    run_lifecycle_check(1);
}

void seki_receive_multi_cmsg_harness(void)
{
    /* CMSG_SPACE(7 * 4) == 48 (constant allocation size; holds two 24-byte cmsgs). */
    run_lifecycle_check(7);
}
