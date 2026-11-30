#ifndef _CAML_SOCKADDR_H
#define _CAML_SOCKADDR_H

#include <arpa/inet.h>
#include <netinet/ip.h>

#include <caml/mlvalues.h>

#include "ocaml_utils.h"

/* [sockaddr_addr] and [sockaddr_port] are tested using [Zero_test_test_sockaddr_h]
   to ensure they remain consistent with [Sockaddr]'s representation. */
static inline struct in_addr sockaddr_addr(value v_sockaddr)
{
  const intnat sockaddr = Int63_val(v_sockaddr);
  const uint32_t addr = htonl(sockaddr >> 16);

  struct in_addr res = { 0 };
  res.s_addr = addr;

  return res;
}

static inline in_port_t sockaddr_port(value v_sockaddr)
{
  const intnat sockaddr = Int63_val(v_sockaddr);
  return htons(sockaddr & 0xFFFF);
}

static inline value val_sockaddr(const struct sockaddr_in * sa)
{
  const intnat addr = ntohl(sa->sin_addr.s_addr);
  const intnat port = ntohs(sa->sin_port);

  // Only allocates on 32 bit systems
  return caml_alloc_int63((addr << 16) | port);
}

static inline value val_sockaddr_addr(const struct in_addr *in_addr)
{
  const intnat addr = ntohl(in_addr->s_addr);
  // Only allocates on 32 bit systems
  return caml_alloc_int63(addr);
}

// Only allocates on 32 bit systems
#define Sockaddr_option_none_val (caml_alloc_int63(Min_long))
// Only allocates on 32 bit systems
#define Sockaddr_addr_option_none_val (caml_alloc_int63(Min_long))

#endif /* _CAML_SOCKADDR_H */
