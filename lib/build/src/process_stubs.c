#define _GNU_SOURCE
#include <errno.h>
#include <poll.h>
#include <signal.h>
#include <stdlib.h>
#include <stdio.h>
#include <string.h>
#include <sys/time.h>
#include <unistd.h>
#ifdef __linux__
#include <sys/prctl.h>
#endif

#include <caml/alloc.h>
#include <caml/fail.h>
#include <caml/memory.h>
#include <caml/mlvalues.h>
#include <caml/signals.h>
#include <caml/unixsupport.h>

/* dup2 restores the descriptor, but a foreign getchar also sets EOF on
   libc's stream. Preserve an EOF or error already present on entry. */
value stag_build_stdin_clean(value unit) {
  (void)unit;
  return Val_bool(!feof(stdin) && !ferror(stdin));
}

value stag_build_clear_stdin(value unit) {
  (void)unit;
  clearerr(stdin);
  return Val_unit;
}

/* Which of [fds] are readable, at end of file or failed, by [timeout_ms]
   (forever if negative): an array of booleans. All false if a signal
   interrupted the wait, for the caller to handle it and wait again. */
value stag_build_poll(value fds, value timeout_ms) {
  CAMLparam2(fds, timeout_ms);
  CAMLlocal1(ready);
  mlsize_t n = Wosize_val(fds);
  struct pollfd *pfds = calloc(n == 0 ? 1 : n, sizeof(struct pollfd));
  if (pfds == NULL) caml_raise_out_of_memory();
  for (mlsize_t i = 0; i < n; i++) {
    pfds[i].fd = Int_val(Field(fds, i));
    pfds[i].events = POLLIN;
  }
  int timeout = Int_val(timeout_ms);
  caml_enter_blocking_section();
  int rc = poll(pfds, (nfds_t)n, timeout);
  int err = errno;
  caml_leave_blocking_section();
  if (rc < 0 && err != EINTR) {
    free(pfds);
    unix_error(err, "poll", Nothing);
  }
  ready = caml_alloc(n, 0);
  for (mlsize_t i = 0; i < n; i++) {
    Store_field(ready, i,
                Val_bool(rc > 0 && (pfds[i].revents & (POLLIN | POLLHUP | POLLERR |
                                                       POLLNVAL)) != 0));
  }
  free(pfds);
  CAMLreturn(ready);
}

#ifndef __linux__
static int g_lifeline = -1;

/* Async-signal-safe: once the lifeline's other end is closed, asks this
   process to end with [SIGTERM]. */
static void check_lifeline(int signal) {
  (void)signal;
  int saved = errno;
  struct pollfd pfd = {.fd = g_lifeline, .events = POLLIN};
  if (poll(&pfd, 1, 0) > 0) kill(getpid(), SIGTERM);
  errno = saved;
}
#endif

/* Sends this process [SIGTERM] once [parent] exits: on Linux, when the kernel
   says so; elsewhere, once [lifeline], a pipe only [parent] can write to,
   reaches its end, which is checked every 100 ms. */
value stag_build_term_with_parent(value parent, value lifeline) {
  CAMLparam2(parent, lifeline);
#ifdef __linux__
  (void)lifeline;
  if (prctl(PR_SET_PDEATHSIG, SIGTERM) != 0) uerror("prctl", Nothing);
#else
  g_lifeline = Int_val(lifeline);
  struct sigaction action;
  memset(&action, 0, sizeof action);
  action.sa_handler = check_lifeline;
  action.sa_flags = SA_RESTART;
  sigemptyset(&action.sa_mask);
  if (sigaction(SIGALRM, &action, NULL) != 0) uerror("sigaction", Nothing);
  struct itimerval every = {{0, 100000}, {0, 100000}};
  if (setitimer(ITIMER_REAL, &every, NULL) != 0) uerror("setitimer", Nothing);
#endif
  /* It may have exited before we asked. */
  if (getppid() != Int_val(parent)) kill(getpid(), SIGTERM);
  CAMLreturn(Val_unit);
}
