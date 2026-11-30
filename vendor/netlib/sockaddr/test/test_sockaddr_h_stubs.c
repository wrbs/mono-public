#include "../src/sockaddr.h"

#include <netinet/ip.h>

#include <caml/alloc.h>
#include <caml/fail.h>
#include <caml/memory.h>
#include <caml/mlvalues.h>

CAMLprim value test_sockaddr_h_sockaddr_to_string(value v_dst_addr)
{
  CAMLparam1 (v_dst_addr);
  CAMLlocal1 (result);

  const struct in_addr in_addr = sockaddr_addr(v_dst_addr);
  const in_port_t      port    = sockaddr_port(v_dst_addr);

  char addr_buf[INET_ADDRSTRLEN];

  if (inet_ntop(AF_INET, &in_addr, addr_buf, sizeof(addr_buf)) == NULL)
    caml_failwith("inet_ntop failed");
  else
    result = caml_alloc_sprintf("%s:%i", addr_buf, ntohs(port));

  CAMLreturn (result);
}

CAMLprim value test_sockaddr_h_val_sockaddr(value v_src_addr)
{
  CAMLparam1 (v_src_addr);

  const struct in_addr in_addr = sockaddr_addr(v_src_addr);
  const in_port_t      port    = sockaddr_port(v_src_addr);

  /* the most common form returned by a call to [recvfrom] */
  struct sockaddr_in sockaddr_in;

  sockaddr_in.sin_family = AF_INET;
  sockaddr_in.sin_port = port;
  sockaddr_in.sin_addr = in_addr;

  CAMLreturn (val_sockaddr(&sockaddr_in));
}

CAMLprim value test_sockaddr_h_val_sockaddr_addr(value v_src_addr)
{
  CAMLparam1 (v_src_addr);

  const struct in_addr in_addr = sockaddr_addr(v_src_addr);
  CAMLreturn (val_sockaddr_addr(&in_addr));
}

CAMLprim value test_sockaddr_h_sockaddr_option_none(value __attribute__((unused)) v_unit)
{
  return Sockaddr_option_none_val;
}

CAMLprim value test_sockaddr_h_sockaddr_addr_option_none(value __attribute__((unused)) v_unit)
{
  return Sockaddr_addr_option_none_val;
}
