#include "conf/miou_backend.h"
#include "miou_utils.h"

#ifdef HAS_KQUEUE

#include <sys/event.h>
#include <unistd.h>
#include <fcntl.h>
#include <errno.h>

#include <caml/alloc.h>
#include <caml/bigarray.h>
#include <caml/fail.h>
#include <caml/memory.h>
#include <caml/mlvalues.h>
#include <caml/signals.h>
#include <caml/unixsupport.h>

CAMLprim value miou_kqueue_create(__unit()) {
  int fd;

#ifdef KQUEUE_CLOEXEC
  fd = kqueuex(KQUEUE_CLOEXEC);
#else
  fd = kqueue();
#endif

  if (fd < 0)
    caml_uerror("kqueue", Nothing);

#ifndef KQUEUE_CLOEXEC
  if (fcntl(fd, F_SETFD, FD_CLOEXEC) == -1) {
    int err = errno;
    close(fd);
    errno = err;
    caml_uerror("fcntl", Nothing);
  }
#endif

  return Val_int(fd);
}

CAMLprim value miou_sizeof_kevent(__unit()) {
  return Val_long(sizeof(struct kevent));
}

CAMLprim value miou_kqueue_wait(value vkqueue, value vchanges,
		                value vchanges_size, value vevents,
				value vevents_size, value vtimeoutns) {
  CAMLparam5(vkqueue, vchanges, vchanges_size, vevents, vevents_size);
  CAMLxparam1(vtimeoutns);

  struct kevent *changes;
  struct kevent *events;
  struct timespec ts, *pts;
  int64_t timeout_ns;
  int kqueue, nchanges, nevents, r;

  kqueue = Long_val(vkqueue);
  nchanges = Long_val(vchanges_size);
  nevents = Long_val(vevents_size);
  timeout_ns = Int64_val(vtimeoutns);
  changes = (struct kevent *)Caml_ba_data_val(vchanges);
  events = (struct kevent *)Caml_ba_data_val(vevents);

  if (timeout_ns < 0) {
    pts = NULL;
  } else {
    ts.tv_sec = (time_t)(timeout_ns / 1000000000);
    ts.tv_nsec = (long)(timeout_ns % 1000000000);
    pts = &ts;
  }

  if (pts != NULL && timeout_ns == 0)
    r = kevent(kqueue, changes, nchanges, events, nevents, pts);
  else {
    caml_enter_blocking_section();
    r = kevent(kqueue, changes, nchanges, events, nevents, pts);
    caml_leave_blocking_section();
  }

  if (r < 0) {
    if (errno == EINTR)
      CAMLreturn(Val_int(0));

    caml_uerror("kevent", Nothing);
  }

  CAMLreturn(Val_int(r));
}

CAMLprim value miou_kqueue_wait_bytecode(value *argv, int argn) {
  return miou_kqueue_wait(argv[0], argv[1], argv[2], argv[3], argv[4],
		          argv[5]);
}

#ifndef NOTE_FILE_POLL
#define NOTE_FILE_POLL 0
#endif

#define Kevent_val(vbuf, vidx) \
	(((struct kevent *)Caml_ba_data_val(vbuf)) + Long_val(vidx))

CAMLprim value miou_kqueue_set(value vbuf, value vidx, value vfd, value vwrite,
		               value voneshot) {
  EV_SET(Kevent_val(vbuf, vidx), Int_val(vfd),
         Bool_val(vwrite) ? EVFILT_WRITE : EVFILT_READ,
	 EV_ADD | (Bool_val(voneshot) ? EV_ONESHOT : 0),
	 Bool_val(vwrite) ? 0 : NOTE_FILE_POLL, 0, 0);
  /* NOTE(dinosaure): about [NOTE_FILE_POLL], see [man EV_SET],
   * [EVFILT_READ] ([vwrite = false]) and [Vnode]:
   *
   * This behavior is different from poll(2), where
   * read events are triggered for regular files
   * unconditionally.  This event can be triggered
   * unconditionally by setting the NOTE_FILE_POLL
   * flag in fflags.
   */
  return Val_unit;
}

CAMLprim value miou_kqueue_fd(value vbuf, value vidx) {
  return Val_int((int)Kevent_val(vbuf, vidx)->ident);
}

CAMLprim value miou_kqueue_is_write(value vbuf, value vidx) {
  return Val_bool(Kevent_val(vbuf, vidx)->filter == EVFILT_WRITE);
}

#endif /* HAS_KQUEUE */
