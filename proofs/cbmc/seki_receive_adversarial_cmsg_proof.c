#define _GNU_SOURCE

#include "seki_wayland_transport.h"

#include <errno.h>
#include <fcntl.h>
#include <stddef.h>
#include <stdint.h>
#include <stdlib.h>
#include <sys/socket.h>
#include <unistd.h>

extern int nondet_int(void);
extern size_t nondet_size_t(void);
extern unsigned char nondet_uchar(void);
extern _Bool nondet_bool(void);

ssize_t recvmsg(int sockfd, struct msghdr *msg, int flags)
{
    (void)sockfd;
    (void)flags;

    if (nondet_bool()) {
        errno = EAGAIN;
        return -1;
    }

    size_t orig_controllen = msg->msg_controllen;
    size_t controllen = nondet_size_t();
    if (nondet_bool()) {
        /* Normal kernel behavior: msg_controllen <= buffer size */
        __CPROVER_assume(controllen <= orig_controllen);
        msg->msg_controllen = controllen;
        if (controllen > 0) {
            __CPROVER_havoc_slice(msg->msg_control, controllen);
        }
    } else {
        /* Adversarial kernel/stub reporting msg_controllen > buffer size */
        __CPROVER_assume(controllen > orig_controllen);
        msg->msg_controllen = controllen;
    }

    int mf = 0;
    if (nondet_bool()) {
        mf |= MSG_CTRUNC;
    }
    if (nondet_bool()) {
        mf |= MSG_TRUNC;
    }
    msg->msg_flags = mf;

    ssize_t received = (ssize_t)nondet_size_t();
    __CPROVER_assume(received >= 0 && (size_t)received <= msg->msg_iov[0].iov_len);
    return received;
}

int fcntl(int fd, int cmd, ...)
{
    (void)fd;
    (void)cmd;
    if (nondet_bool()) {
        errno = EBADF;
        return -1;
    }
    return 0;
}

int close(int fd)
{
    (void)fd;
    return 0;
}

void seki_receive_adversarial_cmsg_harness(void)
{
    uint8_t byte_buf[4];
    int fd_buf[2];
    ssize_t byte_count = -1;
    size_t fd_count = 99;
    int err = 99;

    size_t byte_capacity = nondet_size_t();
    __CPROVER_assume(byte_capacity >= 1 && byte_capacity <= sizeof(byte_buf));

    /* Constant fd_capacity keeps calloc's size concrete (24 bytes) for fast SAT solving. */
    size_t fd_capacity = 2;

    int status = seki_receive_message(
        nondet_int(),
        byte_buf,
        byte_capacity,
        fd_buf,
        fd_capacity,
        &byte_count,
        &fd_count,
        &err);

    __CPROVER_assert(status >= SEKI_RECV_OK && status <= SEKI_RECV_DATA_TRUNCATED,
                     "status is a valid enum value");
    if (status == SEKI_RECV_OK) {
        __CPROVER_assert(fd_count <= fd_capacity, "returned fd_count within capacity");
        __CPROVER_assert(byte_count >= 0 && (size_t)byte_count <= byte_capacity,
                         "returned byte_count within capacity");
    } else {
        __CPROVER_assert(fd_count == 0, "fd_count zeroed on every error status");
    }
}
