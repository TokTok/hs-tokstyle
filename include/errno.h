#pragma once

#include "types.h"

enum {
  EINTR = 4,
  EBADF = 9,
  EAGAIN = 11,
  EWOULDBLOCK = EAGAIN,
  ENOTCONN = 107,
  EINPROGRESS = 115,
};

extern int errno;

int strerror_r(int errnum, char *buf, __size_t buflen);
