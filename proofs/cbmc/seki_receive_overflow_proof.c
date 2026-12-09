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

ssize_t recvmsg(int sockfd, struct msghdr *msg, int flags)
{
    (void)sockfd;
    (void)flags;
    msg->msg_controllen = 0;
    msg->msg_flags = 0;
    return 0;
}

void seki_receive_overflow_harness(void)
{
    int socket_fd = nondet_int();
    uint8_t byte_buf[1] = {0};
    int fd_buf[1] = {0};
    ssize_t byte_count = -1;
    size_t fd_count = 99;
    int err = 99;

    uint8_t *bytes_arg = nondet_bool() ? byte_buf : NULL;
    int *fds_arg = nondet_bool() ? fd_buf : NULL;
    size_t byte_capacity = nondet_size_t();
    size_t fd_capacity = nondet_size_t();

    int status = seki_receive_message(
        socket_fd,
        bytes_arg,
        byte_capacity,
        fds_arg,
        fd_capacity,
        &byte_count,
        &fd_count,
        &err);

    size_t max_fds = ((size_t)PTRDIFF_MAX - (CMSG_SPACE(0) + (sizeof(size_t) - 1))) / sizeof(int);
    if (bytes_arg == NULL || fds_arg == NULL ||
        byte_capacity == 0 || fd_capacity == 0 || fd_capacity > max_fds) {
        __CPROVER_assert(status == SEKI_RECV_SYSCALL_ERROR && err == EINVAL,
                         "invalid or overflowing args fail with EINVAL");
        __CPROVER_assert(byte_count == 0 && fd_count == 0,
                         "counts zeroed on invalid args");
    } else if (status == SEKI_RECV_SYSCALL_ERROR) {
        __CPROVER_assert(err == ENOMEM, "allocation failure sets ENOMEM");
        __CPROVER_assert(byte_count == 0 && fd_count == 0,
                         "counts zeroed on OOM");
    } else {
        __CPROVER_assert(status == SEKI_RECV_OK && byte_count == 0 && fd_count == 0,
                         "empty receive succeeds cleanly");
    }
}
