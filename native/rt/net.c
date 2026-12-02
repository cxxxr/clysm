/* net.c — TCP and Unix domain sockets of a native program
 * (runtime/native.lisp: %TCP-CONNECT and the others); a connection is its
 * file descriptor */
#include "clysm-rt.h"
#include <stdio.h>
#include <errno.h>
#include <netdb.h>
#include <unistd.h>
#include <fcntl.h>
#include <sys/socket.h>
#include <sys/un.h>
#include <netinet/in.h>
#include <netinet/tcp.h>

static _Thread_local char net_error[256];

/* the reason of the last failure of these functions */
const char *clysm_net_error(void) { return net_error; }

static void tcp_options(int fd) {
  int one = 1;
  setsockopt(fd, IPPROTO_TCP, TCP_NODELAY, &one, sizeof one);
#ifdef SO_NOSIGPIPE
  setsockopt(fd, SOL_SOCKET, SO_NOSIGPIPE, &one, sizeof one);
#endif
}

/* the addresses of HOST:PORT (an addrinfo list, freed by
 * clysm_tcp_addresses_free), or 0 */
uint64_t clysm_tcp_addresses(const char *host, int32_t port) {
  struct addrinfo hints = {0}, *res;
  char service[16];
  snprintf(service, sizeof service, "%d", port);
  hints.ai_family = AF_UNSPEC;
  hints.ai_socktype = SOCK_STREAM;
  int e = getaddrinfo(host, service, &hints, &res);
  if (e != 0) { snprintf(net_error, sizeof net_error, "%s", gai_strerror(e)); return 0; }
  return (uint64_t)(uintptr_t)res;
}
void clysm_tcp_addresses_free(uint64_t a) { freeaddrinfo((struct addrinfo *)(uintptr_t)a); }
/* the next address after A, or 0 */
uint64_t clysm_tcp_address_next(uint64_t a) { return (uint64_t)(uintptr_t)((struct addrinfo *)(uintptr_t)a)->ai_next; }

/* start connecting to the address A without waiting: the socket (its
 * connection made or in progress: wait until it can be written, then
 * clysm_tcp_connect_finish), or -1 */
int32_t clysm_tcp_connect_start(uint64_t a) {
  struct addrinfo *ai = (struct addrinfo *)(uintptr_t)a;
  int fd = socket(ai->ai_family, ai->ai_socktype, ai->ai_protocol);
  if (fd < 0) { snprintf(net_error, sizeof net_error, "%s", strerror(errno)); return -1; }
  fcntl(fd, F_SETFL, fcntl(fd, F_GETFL) | O_NONBLOCK);
  if (connect(fd, ai->ai_addr, ai->ai_addrlen) != 0 && errno != EINPROGRESS) {
    snprintf(net_error, sizeof net_error, "%s", strerror(errno));
    close(fd);
    return -1;
  }
  return fd;
}

/* 0 if the connection of FD (clysm_tcp_connect_start) is made: the socket
 * blocks again; else -1 (it is closed) */
int32_t clysm_tcp_connect_finish(int32_t fd) {
  int err = 0;
  socklen_t len = sizeof err;
  if (getsockopt(fd, SOL_SOCKET, SO_ERROR, &err, &len) != 0) err = errno;
  if (err != 0) {
    snprintf(net_error, sizeof net_error, "%s", strerror(err));
    close(fd);
    return -1;
  }
  fcntl(fd, F_SETFL, fcntl(fd, F_GETFL) & ~O_NONBLOCK);
  tcp_options(fd);
  return 0;
}

/* a connection to the Unix domain socket PATH, or -1 */
int32_t clysm_local_connect(const char *path) {
  struct sockaddr_un a = {0};
  a.sun_family = AF_UNIX;
  if (strlen(path) >= sizeof a.sun_path) { snprintf(net_error, sizeof net_error, "the path is too long"); return -1; }
  strcpy(a.sun_path, path);
  int fd = socket(AF_UNIX, SOCK_STREAM, 0);
  if (fd < 0 || connect(fd, (struct sockaddr *)&a, sizeof a) != 0) {
    snprintf(net_error, sizeof net_error, "%s", strerror(errno));
    if (fd >= 0) close(fd);
    return -1;
  }
  return fd;
}

/* a socket listening on HOST (NULL: all interfaces) and PORT (0: any), or
 * -1; *PORT_OUT is its port */
int32_t clysm_tcp_listen(const char *host, int32_t port, int32_t *port_out) {
  struct addrinfo hints = {0}, *res;
  char service[16];
  snprintf(service, sizeof service, "%d", port);
  hints.ai_family = AF_INET;
  hints.ai_socktype = SOCK_STREAM;
  hints.ai_flags = AI_PASSIVE;
  int e = getaddrinfo(host, service, &hints, &res);
  if (e != 0) { snprintf(net_error, sizeof net_error, "%s", gai_strerror(e)); return -1; }
  int fd = socket(res->ai_family, res->ai_socktype, res->ai_protocol);
  int one = 1;
  if (fd >= 0) setsockopt(fd, SOL_SOCKET, SO_REUSEADDR, &one, sizeof one);
  if (fd < 0 || bind(fd, res->ai_addr, res->ai_addrlen) != 0 || listen(fd, 64) != 0) {
    snprintf(net_error, sizeof net_error, "%s", strerror(errno));
    if (fd >= 0) close(fd);
    freeaddrinfo(res);
    return -1;
  }
  freeaddrinfo(res);
  struct sockaddr_in a;
  socklen_t len = sizeof a;
  getsockname(fd, (struct sockaddr *)&a, &len);
  *port_out = ntohs(a.sin_port);
  return fd;
}

/* the next connection to the server FD, or -1 */
int32_t clysm_tcp_accept(int32_t fd) {
  int c;
  while ((c = accept(fd, NULL, NULL)) < 0 && errno == EINTR) {}
  if (c < 0) snprintf(net_error, sizeof net_error, "%s", strerror(errno));
  return c;
}
