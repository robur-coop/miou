type bigstring = (char, Bigarray.int8_unsigned_elt, Bigarray.c_layout) Bigarray.Array1.t

module C = struct
  external create : unit -> Unix.file_descr = "miou_kqueue_create"
  external sizeof_kevent : unit -> int = "miou_sizeof_kevent"

  external wait :
       Unix.file_descr
    -> bigstring -> int
    -> bigstring -> int
    -> int64
    -> int = "miou_kqueue_wait_bytecode" "miou_kqueue_wait"

  external set :
       bigstring
    -> int
    -> Unix.file_descr
    -> bool
    -> bool
    -> unit = "miou_kqueue_set"
  [@@noalloc]

  external file_descr :
       bigstring
    -> int
    -> Unix.file_descr = "miou_kqueue_fd"
  [@@noalloc]

  external is_write :
       bigstring
    -> int
    -> bool = "miou_kqueue_is_write"
  [@@noalloc]
end

let () = assert (Obj.is_int (Obj.repr Unix.stdout))
let _sizeof_kevent = C.sizeof_kevent ()
let invalid_fd : Unix.file_descr = Obj.magic (-1)
let create () = C.create ()
let close t = if t <> invalid_fd then Unix.close t

type events = { mutable buf : bigstring; mutable out : bigstring; mutable length : int; max : int }

let events max =
  let buf = Bigarray.(Array1.create char c_layout) (max * _sizeof_kevent) in
  let out = Bigarray.(Array1.create char c_layout) (max * _sizeof_kevent) in
  { buf; out; length= 0; max }

type kqueue_timeout = Infinite | No_wait | Nanoseconds of int64

let from_events { max; _ } =
  Bigarray.(Array1.create char c_layout) (max * _sizeof_kevent)

let wait t events timeout =
  let timeout = match timeout with
    | Infinite -> Int64.minus_one
    | No_wait -> 0L
    | Nanoseconds ns -> if Int64.compare ns 0L < 0 then 0L else ns in
  let length = events.length in
  events.length <- 0;
  C.wait t events.buf length events.out events.max timeout
