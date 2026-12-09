#define _GNU_SOURCE

#include "seki_wayland_transport.h"

#include <errno.h>
#include <stddef.h>
#include <stdint.h>
#include <stdlib.h>
#include <string.h>
#include <sys/socket.h>

extern int nondet_int(void);
extern size_t nondet_size_t(void);
extern uint8_t nondet_uint8_t(void);
extern _Bool nondet_bool(void);

#define MAX_BYTES 8
#define MAX_FDS 4

static int g_expected_socket;
static const uint8_t *g_expected_bytes;
static size_t g_expected_byte_count;
static const int *g_expected_fds;
static size_t g_expected_fd_count;
static _Bool g_sendmsg_called;
static int g_sendmsg_errno;

ssize_t sendmsg(int sockfd, const struct msghdr *msg, int flags)
{
    g_sendmsg_called = 1;
    __CPROVER_assert(sockfd == g_expected_socket, "socket_fd forwarded");
    __CPROVER_assert(flags == MSG_NOSIGNAL, "MSG_NOSIGNAL set");
    __CPROVER_assert(msg != NULL, "msghdr non-null");
    __CPROVER_assert(msg->msg_iovlen == 1, "single iovec");
    __CPROVER_assert(msg->msg_iov != NULL, "iov non-null");
    __CPROVER_assert(msg->msg_iov[0].iov_base == (void *)g_expected_bytes, "iov_base matches");
    __CPROVER_assert(msg->msg_iov[0].iov_len == g_expected_byte_count, "iov_len matches");

    if (g_expected_fd_count == 0) {
        __CPROVER_assert(msg->msg_control == NULL && msg->msg_controllen == 0,
                         "no control buffer when fd_count == 0");
    } else {
        __CPROVER_assert(msg->msg_control != NULL, "control buffer present");
        __CPROVER_assert(msg->msg_controllen == CMSG_SPACE(g_expected_fd_count * sizeof(int)),
                         "msg_controllen matches CMSG_SPACE");
        struct msghdr copy = *msg;
        struct cmsghdr *hdr = CMSG_FIRSTHDR(&copy);
        __CPROVER_assert(hdr != NULL, "CMSG_FIRSTHDR non-null");
        __CPROVER_assert(hdr->cmsg_level == SOL_SOCKET, "cmsg_level is SOL_SOCKET");
        __CPROVER_assert(hdr->cmsg_type == SCM_RIGHTS, "cmsg_type is SCM_RIGHTS");
        __CPROVER_assert(hdr->cmsg_len == CMSG_LEN(g_expected_fd_count * sizeof(int)),
                         "cmsg_len matches CMSG_LEN");
        unsigned char *data = CMSG_DATA(hdr);
        for (size_t i = 0; i < g_expected_fd_count; ++i) {
            int sent_fd;
            memcpy(&sent_fd, data + i * sizeof(int), sizeof(int));
            __CPROVER_assert(sent_fd == g_expected_fds[i], "copied fd matches input");
        }
        __CPROVER_assert(CMSG_NXTHDR(&copy, hdr) == NULL, "exactly one cmsg header");
    }

    if (nondet_bool()) {
        g_sendmsg_errno = EAGAIN;
        errno = g_sendmsg_errno;
        return -1;
    }

    ssize_t sent = (ssize_t)nondet_size_t();
    __CPROVER_assume(sent >= 0 && (size_t)sent <= g_expected_byte_count);
    return sent;
}

void seki_send_message_harness(void)
{
    uint8_t byte_buf[MAX_BYTES];
    int fd_buf[MAX_FDS];
    for (size_t i = 0; i < MAX_BYTES; ++i) {
        byte_buf[i] = nondet_uint8_t();
    }
    for (size_t i = 0; i < MAX_FDS; ++i) {
        fd_buf[i] = nondet_int();
    }

    int socket_fd = nondet_int();
    size_t byte_count = nondet_size_t();
    size_t fd_count = nondet_size_t();
    __CPROVER_assume(byte_count <= MAX_BYTES);
    __CPROVER_assume(fd_count <= MAX_FDS);

    g_expected_socket = socket_fd;
    g_expected_bytes = byte_buf;
    g_expected_byte_count = byte_count;
    g_expected_fds = fd_buf;
    g_expected_fd_count = fd_count;
    g_sendmsg_called = 0;
    g_sendmsg_errno = 0;

    int err = 0;
    ssize_t sent = seki_send_message(socket_fd, byte_buf, byte_count, fd_buf, fd_count, &err);

    if (fd_count > 0 && byte_count == 0) {
        __CPROVER_assert(!g_sendmsg_called, "sendmsg not called for empty payload with fds");
        __CPROVER_assert(sent == -1 && err == EINVAL, "returns -1 with EINVAL");
    } else if (!g_sendmsg_called) {
        /* Only possible when calloc returned NULL */
        __CPROVER_assert(fd_count > 0 && sent == -1 && err == ENOMEM,
                         "OOM returns -1 with ENOMEM");
    } else if (sent < 0) {
        __CPROVER_assert(sent == -1 && err == g_sendmsg_errno,
                         "syscall error propagates errno");
    } else {
        __CPROVER_assert((size_t)sent <= byte_count, "sent count within byte_count");
    }
}
