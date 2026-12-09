#define _GNU_SOURCE

#include "seki_wayland_transport.h"

#include <errno.h>
#include <stddef.h>
#include <stdint.h>
#include <stdlib.h>
#include <sys/socket.h>

extern int nondet_int(void);
extern size_t nondet_size_t(void);
extern _Bool nondet_bool(void);

/*
 * Model calloc across the entire 64-bit size_t space:
 * - Assert every allocation request is well-formed (no wraparound to 0, <= PTRDIFF_MAX).
 * - Simulate OOM for sizes larger than our 1-FD test buffer (and nondeterministically
 *   for small sizes) so all 2^64 values of fd_count are checked for arithmetic overflow
 *   without requiring an unbounded caller fd array.
 */
void *calloc(size_t nmemb, size_t size)
{
    __CPROVER_assert(nmemb == 1, "calloc nmemb is 1");
    __CPROVER_assert(size >= CMSG_SPACE(0) && size <= (size_t)PTRDIFF_MAX,
                     "control_size is in [CMSG_SPACE(0), PTRDIFF_MAX]");
    if (size > CMSG_SPACE(sizeof(int)) || nondet_bool()) {
        return NULL;
    }
    return __CPROVER_allocate(size, 1);
}

ssize_t sendmsg(int sockfd, const struct msghdr *msg, int flags)
{
    (void)sockfd;
    (void)msg;
    __CPROVER_assert(flags == MSG_NOSIGNAL, "sendmsg uses MSG_NOSIGNAL");
    if (nondet_bool()) {
        errno = EPIPE;
        return -1;
    }
    return 0;
}

void seki_send_overflow_harness(void)
{
    int socket_fd = nondet_int();
    uint8_t byte_buf[1] = {0x42};
    int fd_buf[2] = {3, 4};
    int err = 0;

    size_t byte_count = nondet_size_t();
    size_t fd_count = nondet_size_t();
    const int *fds_arg = nondet_bool() ? fd_buf : NULL;

    ssize_t res = seki_send_message(
        socket_fd,
        byte_buf,
        byte_count,
        fds_arg,
        fd_count,
        &err);

    if (fd_count > 0 && (byte_count == 0 || fds_arg == NULL)) {
        __CPROVER_assert(res == -1 && err == EINVAL,
                         "invalid args with fds fail with EINVAL");
    }
    if (fd_count > ((size_t)PTRDIFF_MAX - (CMSG_SPACE(0) + (sizeof(size_t) - 1))) / sizeof(int)) {
        __CPROVER_assert(res == -1 && err == EINVAL,
                         "overflowing fd_count rejected with EINVAL");
    }
}
