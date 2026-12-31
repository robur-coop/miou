type impossible = |

external reraise : exn -> 'a = "%reraise"

module Backoff = Miou_backoff
module Queue = Miou_queue
module State = Miou_state
module Pqueue = Miou_pqueue
module Logs = Miou_logs
module Fmt = Miou_fmt
module Gen = Miou_gen
module Trace = Miou_trace
open Miou_sync
module Trigger = Trigger
module Computation = Computation
module Promise_uid = Gen.Make ()
module Domain_uid = Gen.Make ()
module Resource_uid = Gen.Make ()
module Syscall_uid = Gen.Make ()

let miou_assert = Sys.getenv_opt "MIOU_ASSERT"

let miou_assert : bool -> 'a =
  match miou_assert with
  | None -> fun value -> assert value
  | Some _ ->
      fun value ->
        if not value then begin
          let bt = Printexc.get_callstack max_int in
          Logs.err (fun m ->
              m "[%d] bad assertion at: %s"
                (Stdlib.Domain.self () :> int)
                (Printexc.raw_backtrace_to_string bt));
          assert false
        end
        else assert true

exception Cancelled
exception Still_has_children
exception Not_a_child
exception No_domain_available
exception Not_owner
exception Resource_leaked
exception No_select_provided

let () =
  Printexc.register_printer @@ function
  | Cancelled -> Some "Miou.Cancelled"
  | Still_has_children -> Some "Miou.Still_has_children"
  | Not_a_child -> Some "Miou.Not_a_child"
  | No_domain_available -> Some "Miou.No_domain_available"
  | Not_owner -> Some "Miou.Not_owner"
  | Resource_leaked -> Some "Miou.Resource_leaked"
  | _ -> None

type 'a r = { uid: Resource_uid.t; value: 'a; finaliser: 'a -> unit }
type resource = Resource : 'a r -> resource [@@unboxed]

module Handler = struct
  type t = { handle: 'a. (unit -> 'a) -> 'a } [@@unboxed]

  let none = { handle= (fun fn -> fn ()) }

  let compose h0 h1 =
    let handle : type a. (unit -> a) -> a =
     fun fn -> h0.handle (fun () -> h1.handle fn)
    in
    { handle }
end

type 'a t = {
    uid: Promise_uid.t
  ; runner: Domain_uid.t
  ; mutable forbid: bool
  ; state: 'a Computation.t
  ; parent: pack option
  ; children: pack Miou_sequence.t
  ; resources: resource Miou_sequence.t
  ; mutable cancelled: (exn * Printexc.raw_backtrace) option
  ; mutable in_parent_children: pack Miou_sequence.node option
  ; cleaned: bool Atomic.t
  ; finalized: bool Atomic.t
  ; handler: Handler.t
}

and pack = Pack : 'a t -> pack [@@unboxed]

module Promise = struct
  module Uid = Promise_uid

  type state = Running | Exited | Finished

  let state : type a. a t -> state =
   fun prm ->
    match Atomic.get (prm.state :> a Computation.state Atomic.t) with
    | Computation.Cancelled _ -> Exited
    | Computation.Returned _ -> Finished
    | Computation.Continue _ -> Running

  let create ?parent ~forbid ?resources:(ress = []) ?handler runner =
    let some { handler; _ } = handler in
    let inherited = Option.fold ~none:Handler.none ~some parent in
    let handler =
      match handler with
      | None -> inherited
      | Some handler -> Handler.compose inherited handler
    in
    let resources = Miou_sequence.create () in
    List.iter Miou_sequence.(add Left resources) ress;
    {
      uid= Promise_uid.gen ()
    ; runner
    ; forbid
    ; state= Computation.create ()
    ; parent= Option.map (fun prm -> Pack prm) parent
    ; children= Miou_sequence.create ()
    ; resources
    ; cancelled= None
    ; in_parent_children= None
    ; cleaned= Atomic.make false
    ; finalized= Atomic.make false
    ; handler
    }

  let[@coverage off] pp ppf ({ uid; runner; _ } as prm) =
    Fmt.pf ppf "[%a:%a](%d)" Domain_uid.pp runner Promise_uid.pp uid
      Obj.(reachable_words (repr prm))

  let[@coverage off] pp_pack ppf (Pack prm) = pp ppf prm
  let has_forbidden { forbid; _ } = forbid
  let children_terminated prm = Miou_sequence.is_empty prm.children
  let is_running { state; _ } = Computation.is_running state
  let uid { uid; _ } = uid
  let set t ~forbid = t.forbid <- forbid

  let raise_if_errored t =
    if not t.forbid then Computation.raise_if_errored t.state

  let exchange t ~forbid =
    let seen = t.forbid in
    t.forbid <- forbid;
    seen

  type nonrec 'a t = 'a t
end

(* - the domain which runs this function **must** be the runner of [self].
   - [self] is **probably** the parent of [child] but, in some situation,
     [clean_children] is called when [self] is a /proxy promise/ like the one
     created and used in [await_{first,one}]. From our previous assertion, even
     if [self] is not the parent of [child], we can safely execute this code.
*)
let clean_children ~self (child : _ t) =
  let runner = Domain_uid.of_int (Stdlib.Domain.self () :> int) in
  miou_assert (Domain_uid.equal self.runner runner);
  Logs.debug (fun m ->
      m "[%a] clean %a into %a" Domain_uid.pp runner Promise.pp child Promise.pp
        self);
  let some (Pack prm) = Promise_uid.equal self.uid prm.uid in
  if Option.fold ~none:false ~some child.parent then
    begin match child.in_parent_children with
    | None -> ()
    | Some node ->
        child.in_parent_children <- None;
        Miou_sequence.remove node;
        let self = Promise_uid.to_int self.uid in
        let child = Promise_uid.to_int child.uid in
        Trace.trace (Trace.Clean { self; child })
    end

type syscall = Syscall : string * Syscall_uid.t * Trigger.t * _ t -> syscall
type signal = Signal : Trigger.t * _ t -> signal
type uid = Syscall_uid.t
type select = block:bool -> uid list -> signal list

type events = {
    select: select
  ; interrupt: unit -> unit
  ; finaliser: unit -> unit
}

type domain_elt =
  | Domain_transfer : _ t * resource * Trigger.t -> domain_elt
  | Domain_create : 'a t * (unit -> 'a) -> domain_elt
  | Domain_cancel : _ t * Printexc.raw_backtrace -> domain_elt
  | Domain_clean : _ t * _ t -> domain_elt
  | Domain_task : 'a t * 'a State.t -> domain_elt
  | Domain_signal : unit t * int * unit State.t -> domain_elt
  | Domain_tick : impossible -> domain_elt

module Run_queue = struct
  type ring = {
      mutable buf: domain_elt array
    ; mutable off: int
    ; mutable len: int
  }

  type t = { clean: ring; cancel: ring; other: ring }

  let dummy : domain_elt = Domain_tick (Obj.magic ())
  let ring () = { buf= Array.make 16 dummy; off= 0; len= 0 }
  let create () = { clean= ring (); cancel= ring (); other= ring () }

  let grow ring =
    let cap = Array.length ring.buf in
    let buf = Array.make (cap * 2) dummy in
    for i = 0 to ring.len - 1 do
      let v = Array.unsafe_get ring.buf ((ring.off + i) land (cap - 1)) in
      Array.unsafe_set buf i v
    done;
    ring.buf <- buf;
    ring.off <- 0

  let push ring value =
    if ring.len = Array.length ring.buf then grow ring;
    Array.unsafe_set ring.buf
      ((ring.off + ring.len) land (Array.length ring.buf - 1))
      value;
    ring.len <- ring.len + 1

  let pop ring =
    let v = Array.unsafe_get ring.buf ring.off in
    Array.unsafe_set ring.buf ring.off dummy;
    ring.off <- (ring.off + 1) land (Array.length ring.buf - 1);
    ring.len <- ring.len - 1;
    v

  let ring_of t = function
    | Domain_clean _ -> t.clean
    | Domain_cancel _ -> t.cancel
    | _ -> t.other

  let add t elt = push (ring_of t elt) elt
  let is_empty t = t.clean.len = 0 && t.cancel.len = 0 && t.other.len = 0

  exception Empty

  let take t =
    if t.clean.len > 0 then pop t.clean
    else if t.cancel.len > 0 then pop t.cancel
    else if t.other.len > 0 then pop t.other
    else raise Empty

  let iter_tasks fn t =
    let ring = t.other in
    let cap = Array.length ring.buf in
    for i = 0 to ring.len - 1 do
      let idx = (ring.off + i) land (cap - 1) in
      let v = Array.unsafe_get ring.buf idx in
      fn v
    done
end

let promise_of_domain_elt = function
  | Domain_tick _ -> .
  | Domain_create (prm, _) -> Pack prm
  | Domain_cancel (prm, _) -> Pack prm
  | Domain_clean (prm, _) -> Pack prm
  | Domain_task (prm, _) -> Pack prm
  | Domain_transfer (prm, _, _) -> Pack prm
  | Domain_signal (prm, _, _) -> Pack prm

type domain = {
    uid: Domain_uid.t
  ; tasks: Run_queue.t
  ; quanta: int
  ; budget: int
  ; g: Random.State.t
  ; events: events
  ; cancelled_syscalls: Syscall_uid.t Queue.t
  ; syscalls: int Atomic.t
  ; hooks: (unit -> unit) Miou_sequence.t
  ; mutable credit: int
}

type 'r continuation = (State.error option, 'r) State.continuation

type pool_elt =
  | Pool_create : 'a t * (unit -> 'a) -> pool_elt
  | Pool_cancel : _ t * Printexc.raw_backtrace -> pool_elt
  | Pool_clean : _ t * _ t -> pool_elt
  | Pool_continue : {
        prm: 'r t
      ; result: State.error option
      ; k: 'r continuation
    }
      -> pool_elt
  | Pool_transfer : _ t * resource * Trigger.t -> pool_elt

let promise_of_pool_elt = function
  | Pool_create (prm, _) -> Pack prm
  | Pool_cancel (prm, _) -> Pack prm
  | Pool_clean (prm, _) -> Pack prm
  | Pool_continue { prm; _ } -> Pack prm
  | Pool_transfer (prm, _, _) -> Pack prm

type dom0_elt =
  | Dom0_continue : {
        prm: 'r t
      ; result: State.error option
      ; k: 'r continuation
    }
      -> dom0_elt
  | Dom0_clean : _ t * _ t -> dom0_elt
  | Dom0_transfer : _ t * resource * Trigger.t -> dom0_elt

type pool = {
    tasks: pool_elt Miou_sequence.t
  ; mutex: Mutex.t
  ; condition_pending_work: Condition.t
  ; condition_all_idle: Condition.t
  ; domains: domain list
  ; dom0: domain
  ; to_dom0: dom0_elt Queue.t
  ; stop: bool Atomic.t
  ; fail: bool ref
  ; working_counter: int ref
  ; domains_counter: int ref
  ; tasks_is_empty: bool Atomic.t
  ; handler: Handler.t
}
(* NOTE(dinosaure): when we create the pool, we do a copy (eg.
   [{ pool with ... }]) to includes spawned domains. To continue sharing mutable
   values when copying, we need to use [ref] rather than [mutable]. *)

(* NOTE(dinosaure): The [tasks_is_empty] variable is used to determine whether
   domains should re-observe the shared heap (via [worker]) to consume a task
   intended for them or continue with the tasks they have to do according to
   their internal heap.

   This means that we don't have to use the system mutex too much and that the
   domain only resynchronises with the shared heap when necessary - i.e. when
   there is a task waiting to be assigned to a domain.

   The value is atomic because it must be observed by several domains. Although
   its modification (Atomic.set) is protected by the mutex, its observation is
   not (so a domain could observe ‘while’ the variable is being modified). *)

let get_domain_from_uid pool ~uid =
  List.find (fun domain -> Domain_uid.equal domain.uid uid) pool.domains

type ty = Concurrent | Parallel of Domain_uid.t
type 'r waiter = { pool: pool; domain: domain; prm: 'r t }

type _ Effect.t +=
  | Spawn : {
        ty: ty
      ; forbid: bool
      ; resources: resource list
      ; handler: Handler.t option
      ; fn: unit -> 'a
    }
      -> 'a t Effect.t

type _ Effect.t += Self : pack Effect.t
type _ Effect.t += Self_domain : domain Effect.t
type _ Effect.t += Get : 'a -> 'a Effect.t
type _ Effect.t += Random : Random.State.t Effect.t
type _ Effect.t += Domains : Domain_uid.t list Effect.t
type _ Effect.t += Await_cancellation : _ t -> unit Effect.t
type _ Effect.t += Cancel : Printexc.raw_backtrace * 'a t -> unit Effect.t
type _ Effect.t += Yield : unit Effect.t
type _ Effect.t += Transfer : resource -> Trigger.t Effect.t

let free =
  let free : type a. a Effect.t -> bool = function
    | Self | Self_domain | Random | Domains -> true
    | _ -> false
  in
  { State.free }
(* NOTE(dinosaure): It is assumed that certain effects have no impact on the
   scheduler and how it works, and are considered {i pure}. For this type of
   effect, we do not want them to consume an {i quanta}, and their use assumes
   the atomicity of an operation from the user's perspective (in the sense that
   a [Effect.perform] of these effects {b does not suspend}). It is important to
   bear in mind that, by default, all effects suspend. *)

let[@coverage off] pp_effect : type a. a Effect.t Fmt.t =
 fun ppf -> function
  | Spawn _ -> Fmt.string ppf "Spawn"
  | Self -> Fmt.string ppf "Self"
  | Self_domain -> Fmt.string ppf "Self_domain"
  | Get _ -> Fmt.string ppf "Get"
  | Random -> Fmt.string ppf "Random"
  | Domains -> Fmt.string ppf "Domains"
  | Await_cancellation prm ->
      Fmt.pf ppf "@[<1>(Await_cancellation@ %a)@]" Promise.pp prm
  | Cancel (_, prm) -> Fmt.pf ppf "@[<1>(Cancel@ %a)@]" Promise.pp prm
  | Yield -> Fmt.string ppf "Yield"
  | Trigger.Await _ -> Fmt.string ppf "Await"
  | _ -> Fmt.string ppf "#effect"

let[@coverage off] _pp_domain_elt ppf = function
  | Domain_create (prm, _fn) ->
      Fmt.pf ppf "@[<1>(Domain_create@ %a)@]" Promise.pp prm
  | Domain_cancel (prm, _) ->
      Fmt.pf ppf "@[<1>(Domain_cancel@ %a)@]" Promise.pp prm
  | Domain_clean (prm, child) ->
      Fmt.pf ppf "@[<1>(Domain_clean@ @[<1>(%a,@ %a0@])@]" Promise.pp prm
        Promise.pp child
  | Domain_task (prm, State.Finished _) ->
      Fmt.pf ppf "@[<1>(Domain_task@ %a:finished)@]" Promise.pp prm
  | Domain_task (prm, State.Suspended (_, eff)) ->
      Fmt.pf ppf "@[<1>(Suspended@ @[<1>(%a,@ %a)@])@]" Promise.pp prm pp_effect
        eff
  | Domain_task (prm, State.Unhandled _) ->
      Fmt.pf ppf "@[<1>(Domain_task@ %a:unhandled)@]" Promise.pp prm
  | Domain_transfer (prm, Resource { uid; _ }, _) ->
      Fmt.pf ppf "@[<1>(Domain_transfer@ %a:%a)@]" Promise.pp prm
        Resource_uid.pp uid
  | Domain_signal (prm, signal, _) ->
      Fmt.pf ppf "@[<1>(Domain_signal@ %a:%d)@]" Promise.pp prm signal
  | Domain_tick _ -> .

module Event = struct
  let spawn ?(kind = `Async) (prm : _ t) =
    let parent =
      match prm.parent with
      | None -> Promise_uid.(to_int null)
      | Some (Pack parent) -> Promise_uid.to_int parent.uid
    in
    let runner = Domain_uid.to_int prm.runner in
    let uid = Promise_uid.to_int prm.uid in
    Trace.trace (Trace.Spawn { uid; parent; runner; kind })

  let location (prm : _ t) (filename, line) =
    let uid = Promise_uid.to_int prm.uid in
    Trace.trace (Trace.Spawn_location { uid; filename; line })

  let run_begin (prm : _ t) =
    let uid = Promise_uid.to_int prm.uid in
    Trace.trace (Trace.Run_begin uid)

  let run_end (prm : _ t) =
    let uid = Promise_uid.to_int prm.uid in
    Trace.trace (Trace.Run_end uid)

  let run_done (prm : _ t) =
    let uid = Promise_uid.to_int prm.uid in
    Trace.trace (Trace.Run_done uid)

  let await (prm : _ t) =
    let uid = Promise_uid.to_int prm.uid in
    Trace.trace (Trace.Await uid)

  let cancel (prm : _ t) =
    let uid = Promise_uid.to_int prm.uid in
    Trace.trace (Trace.Cancel uid)

  let cancelled (prm : _ t) =
    let uid = Promise_uid.to_int prm.uid in
    Trace.trace (Trace.Cancelled uid)

  let resume (prm : _ t) =
    let uid = Promise_uid.to_int prm.uid in
    Trace.trace (Trace.Resume uid)

  let suspend (prm : _ t) name =
    let uid = Promise_uid.to_int prm.uid in
    Trace.trace (Trace.Suspend { name; uid })

  let continue (prm : _ t) name =
    let uid = Promise_uid.to_int prm.uid in
    Trace.trace (Trace.Continue { name; uid })

  let yield (prm : _ t) =
    let uid = Promise_uid.to_int prm.uid in
    Trace.trace (Trace.Yield uid)

  let still_has_children (prm : _ t) =
    let uid = Promise_uid.to_int prm.uid in
    Trace.trace (Trace.Still_has_children uid)

  let resource_leaked (prm : _ t) =
    let uid = Promise_uid.to_int prm.uid in
    Trace.trace (Trace.Resource_leaked uid)

  let not_a_child ~(self : _ t) (prm : _ t) =
    let self = Promise_uid.to_int self.uid in
    let prm = Promise_uid.to_int prm.uid in
    Trace.trace (Trace.Not_a_child { self; prm })

  let not_owner (prm : _ t) (Resource { uid= ruid; _ }) =
    let puid = Promise_uid.to_int prm.uid in
    let ruid = Resource_uid.to_int ruid in
    Trace.trace (Trace.Not_owner { ruid; puid })

  let attach ~(prm : _ t) (Resource { uid= ruid; _ }) =
    let ruid = Resource_uid.to_int ruid in
    let puid = Promise_uid.to_int prm.uid in
    Trace.trace (Trace.Attach { ruid; puid })

  let detach ~(prm : _ t) (Resource { uid= ruid; _ }) =
    let ruid = Resource_uid.to_int ruid in
    let puid = Promise_uid.to_int prm.uid in
    Trace.trace (Trace.Detach { ruid; puid })
end

let add_into_domain domain elt =
  let runner = Domain_uid.of_int (Stdlib.Domain.self () :> int) in
  miou_assert (Domain_uid.equal runner domain.uid);
  Run_queue.add domain.tasks elt

let transfer_dom0_tasks pool =
  if not (Queue.is_empty pool.to_dom0) then
    let elts = Queue.transfer pool.to_dom0 in
    let f v =
      let v =
        match v with
        | Dom0_continue { prm; result; k } ->
            let state = State.suspended_with k (Get result) in
            Domain_task (prm, state)
        | Dom0_clean (prm, child) -> Domain_clean (prm, child)
        | Dom0_transfer (prm, res, trigger) ->
            Domain_transfer (prm, res, trigger)
      in
      add_into_domain pool.dom0 v
    in
    Queue.iter ~f elts

type signal_retrieved =
  | Signal_retrieved : int * (int -> unit) -> signal_retrieved

let signals = Queue.create ()
let dom0_interrupt = Atomic.make ignore

module Domain = struct
  module Uid = Domain_uid

  let create ?(quanta = 1) ?poll:(budget = 0) ~events g uid =
    let tasks = Run_queue.create () in
    {
      uid
    ; tasks
    ; quanta
    ; budget
    ; g
    ; events= events uid
    ; syscalls= Atomic.make 0
    ; cancelled_syscalls= Queue.create ()
    ; hooks= Miou_sequence.create ()
    ; credit= 0
    }

  (* NOTE(dinosaure): as far as [event.interrupt] is domain-safe (which should
     be the case), [interrupt] is domain-safe. We also avoid the case where a
     domain would like to interrupt itself (it's a noop). *)
  let interrupt pool ~domain:uid =
    let runner = Domain_uid.of_int (Stdlib.Domain.self () :> int) in
    if Domain_uid.equal uid runner = false then begin
      Logs.debug (fun m ->
          m "[%a] interrupts [%a]" Domain_uid.pp runner Domain_uid.pp uid);
      let domain =
        List.find
          (fun dom -> Domain_uid.equal uid dom.uid)
          (pool.dom0 :: pool.domains)
      in
      domain.events.interrupt ()
    end

  let interrupt_parent pool prm =
    match prm.parent with
    | None -> ()
    | Some (Pack parent) -> interrupt pool ~domain:parent.runner

  (* These functions can be used to add items to be done to the various domains.
     There are 3 cases:
     - Add an item to the domain used to execute the code:
       [assert (Stdlib.Domain.self () = domain.uid)]
     - Adding an item to a domain via the pool. This operation has no
       constraints but uses a mutex for synchronisation.
     - Adding an item to [dom0]. [dom0] has its own synchronisation mechanism
       with an atomic queue, so there are no constraints. [dom0] also accepts a
       more restricted set of operations than the other domains (for example,
       you cannot create a task in [dom0]).

     [add_into_domain] can be used if you are in [dom0] and want to add an item
     to [dom0]. In other words, [add_into_domain] is intra-domain communication,
     whereas [add_into_pool] and [add_into_dom0] are inter-domain communication.
  *)
  let add_into_domain = add_into_domain

  let add_into_pool pool elt =
    let direction =
      match elt with
      | Pool_cancel _ -> Miou_sequence.Left
      | _ -> Miou_sequence.Right
    in
    Mutex.lock pool.mutex;
    Atomic.set pool.tasks_is_empty false;
    Miou_sequence.add direction pool.tasks elt;
    Condition.broadcast pool.condition_pending_work;
    Mutex.unlock pool.mutex;
    let (Pack prm) = promise_of_pool_elt elt in
    interrupt pool ~domain:prm.runner

  let add_into_dom0 pool elt =
    Queue.enqueue pool.to_dom0 elt;
    if (Stdlib.Domain.self () :> int) <> 0 then pool.dom0.events.interrupt ()

  let cancel pool domain ~backtrace:bt prm =
    (* The promise given does not necessarily belong to the [domain] currently
       in use (the assertion [prm.runner <> domain.uid] exists). However, it is
       impossible for a promise belonging to [dom0] to be executed by another
       domain ([domain.uid <> 0]). We put an [assert false] about such case. When
       we are sure that the current domain is the promise's domain, we can
       directly add [Domain_cancel] into the domain's queue. *)
    let runner = Domain_uid.of_int (Stdlib.Domain.self () :> int) in
    miou_assert (Domain_uid.equal domain.uid runner);
    Logs.debug (fun m ->
        m "[%a] signals to cancel %a" Domain_uid.pp domain.uid Promise.pp prm);
    match (Domain_uid.to_int prm.runner, Domain_uid.to_int runner) with
    | 0, 0 -> add_into_domain domain (Domain_cancel (prm, bt))
    | 0, _ -> miou_assert false
    | _ when Domain_uid.equal prm.runner runner ->
        add_into_domain domain (Domain_cancel (prm, bt))
    | _ -> add_into_pool pool (Pool_cancel (prm, bt))

  let release_resource domain prm (Resource { uid; value; finaliser }) =
    try finaliser value
    with exn ->
      Logs.err (fun m ->
          m "[%a] unexpected exception from the finaliser of [%a](%a): %s"
            Domain_uid.pp domain.uid Resource_uid.pp uid Promise.pp prm
            (Printexc.to_string exn))

  (* NOTE(dinosaure): there may be a situation where a task no longer has the
     resources and attempts to pass them on to its child (via [~give]), but that
     child has not yet been executed (or, worse still, the task is cancelled
     before it even runs).

     In this specific case, the [Spawn] effect has resources that will never be
     released; these must be released if [prm.finalized] has not been set
     correctly. *)
  let release_resources_in_flight domain prm = function
    | State.Suspended (_, Spawn { resources; _ })
      when Atomic.get prm.finalized = false ->
        let f (Resource { uid; _ } as res) =
          let equal (Resource { uid= uid'; _ }) = Resource_uid.equal uid uid' in
          (* [not (exists equal resources)] takes the resources that exist in
             [Spawn] but do not yet exist in [prm.resources]. *)
          if not (Miou_sequence.exists equal prm.resources) then
            release_resource domain prm res
        in
        List.iter f resources
    | _ -> ()

  (* NOTE(dinosaure): [handle] is actually idempotent which means that it does
     things according to the given [state] only once. It's especially true for
     [State.Finished (Error _)] and [State.Finished (Ok _)] where some
     finalisers are executed. We must ensure that they are executed only one
     time. [prm.finalized] gives to us the ability to **not** execute two (or
     more) times these finalisers.

     This addition ([prm.finalized]) prevents [Trace.run_done] from being
     called more than once. Other operations such as:
     - releasing resources
     - changing the promise’s state
     - interrupting the parent
     - or cancelling subtasks

     will also only be executed once. Previously, the fact that these
     operations were executed multiple times was not a problem:
     - we 'clean' the resources; a second call to handle does not double-free
       the resources
     - changing the state from [try_cancel] to [try_cancel] or from [try_return]
       to [try_return] (because of double calls to handle) was not a problem,
       but with this [prm.finalized], the model is clearer
     - the non-executed parent’s interruption (on the second time) saves us from
       a signal
     - cancelling subtasks could pollute our queues, but this had no impact (2
       [Domain_cancel]s on a task don’t matter). This saves us from unnecessary
       [Domain_cancel] pollution. *)
  let handle pool domain prm state =
    let runner = Domain_uid.of_int (Stdlib.Domain.self () :> int) in
    miou_assert (Domain_uid.equal runner domain.uid);
    miou_assert (Domain_uid.equal prm.runner domain.uid);
    match state with
    | (State.Suspended _ | State.Unhandled _) as state ->
        add_into_domain domain (Domain_task (prm, state))
    | State.Finished (Error (exn, bt)) ->
        if Atomic.compare_and_set prm.finalized false true then begin
          Event.run_done prm;
          Logs.debug (fun m ->
              m "[%a] finished a promise %a with exception %s\n%s" Domain_uid.pp
                domain.uid Promise.pp prm (Printexc.to_string exn)
                (Printexc.raw_backtrace_to_string bt));
          let f = release_resource domain prm in
          Miou_sequence.iter ~f prm.resources;
          Miou_sequence.drop prm.resources;
          let f (Pack prm) = cancel pool domain ~backtrace:bt prm in
          Miou_sequence.iter ~f prm.children;
          ignore (Computation.try_cancel prm.state (exn, bt));
          interrupt_parent pool prm;
          miou_assert (Option.is_some (Computation.cancelled prm.state))
        end
    | State.Finished (Ok value) ->
        if Miou_sequence.is_empty prm.resources = false then begin
          let f = release_resource domain prm in
          Miou_sequence.iter ~f prm.resources;
          Miou_sequence.drop prm.resources;
          Event.resource_leaked prm;
          raise_notrace Resource_leaked
        end;
        if Promise.children_terminated prm = false then begin
          Event.still_has_children prm;
          raise_notrace Still_has_children
        end;
        if Atomic.compare_and_set prm.finalized false true then begin
          Event.run_done prm;
          interrupt_parent pool prm;
          ignore (Computation.try_return prm.state value)
        end

  let propagate_cancellation trigger (pool, possibly_cancelled) child =
    match Computation.cancelled possibly_cancelled.state with
    | None -> Computation.detach possibly_cancelled.state trigger
    | Some (exn, bt) -> (
        let runner = Domain_uid.of_int (Stdlib.Domain.self () :> int) in
        let cancelled = possibly_cancelled in
        ignore (Computation.try_cancel child.state (exn, bt));
        match (Domain_uid.to_int child.runner, Domain_uid.to_int runner) with
        | 0, 0 -> add_into_domain pool.dom0 (Domain_cancel (child, bt))
        | 0, _ -> miou_assert false
        | _ ->
            (* [propagate_cancellation] can be called by the [child] or its
               parent ([possibly_cancelled]). Promises can exist in 2 different
               domains. We therefore need to check that the domain that executes
               the function is the same as the one that holds the parent. *)
            if
              Domain_uid.equal child.runner runner
              && Domain_uid.equal cancelled.runner runner
            then
              let domain = get_domain_from_uid pool ~uid:cancelled.runner in
              add_into_domain domain (Domain_cancel (child, bt))
            else add_into_pool pool (Pool_cancel (child, bt)))

  let canceller pool ~self (child : _ t) =
    let trigger = Trigger.create () in
    miou_assert
      (Trigger.on_signal trigger (pool, self) child propagate_cancellation);
    miou_assert (Computation.try_attach self.state trigger);
    miou_assert (Computation.try_attach child.state trigger)

  let clean_resources prm resources =
    let to_delete = ref [] in
    let f ({ Miou_sequence.data= Resource { uid; _ }; _ } as node) =
      if
        List.exists
          (fun (Resource { uid= uid'; _ }) -> Resource_uid.equal uid uid')
          resources
      then to_delete := node :: !to_delete
    in
    Miou_sequence.iter_node ~f prm.resources;
    List.iter Miou_sequence.remove !to_delete

  let perform : pool -> domain -> 'x t -> State.perform =
   fun pool domain prm ->
    let open State in
    let perform : type a b. (a, b) State.handler =
     fun k eff ->
      match eff with
      | Get value -> k (Operation.return value)
      | Self -> k (Operation.return (Pack prm))
      | Self_domain -> k (Operation.return domain)
      | Random -> k (Operation.return domain.g)
      | Domains ->
          let domains = List.map (fun { uid; _ } -> uid) pool.domains in
          k (Operation.return domains)
      | Spawn { ty= Concurrent; forbid; resources; handler; fn } ->
          clean_resources prm resources;
          let parent = prm in
          let prm' =
            Promise.create ~parent ~forbid ~resources ?handler domain.uid
          in
          canceller pool ~self:prm prm';
          Miou_sequence.(add Left) prm.children (Pack prm');
          prm'.in_parent_children <-
            Some Miou_sequence.(peek_node Left prm.children);
          Event.spawn prm';
          add_into_domain domain (Domain_create (prm', fn));
          k (Operation.return prm')
      | Spawn { ty= Parallel runner; forbid; resources; handler; fn } ->
          clean_resources prm resources;
          let parent = prm in
          let prm' =
            Promise.create ~parent ~forbid ~resources ?handler runner
          in
          canceller pool ~self:prm prm';
          Miou_sequence.(add Left) prm.children (Pack prm');
          prm'.in_parent_children <-
            Some Miou_sequence.(peek_node Left prm.children);
          Event.spawn ~kind:`Parallel prm';
          add_into_pool pool (Pool_create (prm', fn));
          k (Operation.return prm')
      | Cancel (backtrace, child) ->
          cancel pool domain ~backtrace child;
          Event.cancel child;
          k (Operation.continue (Await_cancellation child))
      | Await_cancellation child as await ->
          if
            Promise.is_running child = false
            (* XXX(dinosaure): [&& Miou_sequence.is_empty child.children] is an
               invalid access spotted by TSan. The goal of this check is to be
               sure that children of our [child] are cancelled too. However,
               [child.cleaned] should be enough. *)
            && Atomic.get child.cleaned
          then begin
            Event.cancelled child;
            k (Operation.return (clean_children ~self:prm child))
          end
          else k (Operation.continue await)
      | Transfer res ->
          let (Pack parent) = Option.get prm.parent in
          let trigger = Trigger.create () in
          if Domain_uid.to_int parent.runner = 0 then
            add_into_dom0 pool (Dom0_transfer (parent, res, trigger))
          else add_into_pool pool (Pool_transfer (parent, res, trigger));
          k (Operation.return trigger)
      | Trigger.Await _ -> k Operation.interrupt
      | Yield -> Event.yield prm; k Operation.yield
      | eff ->
          let bt = Printexc.get_callstack max_int in
          k (Operation.fail ~backtrace:bt (Effect.Unhandled eff))
    in
    { perform }

  let resume : type r. Trigger.t -> r waiter -> r continuation -> unit =
   fun trigger { pool; domain; prm } k ->
    let runner = Domain_uid.of_int (Stdlib.Domain.self () :> int) in
    if not (Promise.has_forbidden prm) then Computation.detach prm.state trigger;
    let result = Computation.cancelled prm.state in
    Event.resume prm;
    if Domain_uid.equal runner domain.uid then
      let state = State.suspended_with k (Get result) in
      add_into_domain domain (Domain_task (prm, state))
    else if Domain_uid.to_int prm.runner = 0 then
      add_into_dom0 pool (Dom0_continue { prm; result; k })
    else add_into_pool pool (Pool_continue { prm; result; k })

  (* It should be noted that continuation of [k] does not mean that the promise
     has ended (it means that the promise **may** have ended). We can find out
     whether the promise has indeed been cancelled (if we give a [Some] value),
     but we need to **re-observe** its status to find out whether it has been
     resolved!

     In other words, await only mentions a change of state towards
     cancellation. *)
  let await pool domain prm trigger k =
    let runner = Domain_uid.of_int (Stdlib.Domain.self () :> int) in
    miou_assert (Domain_uid.equal runner domain.uid);
    miou_assert (Domain_uid.equal prm.runner domain.uid);
    let waiter = { pool; domain; prm } in
    match Promise.has_forbidden prm with
    | true ->
        (* The promise has forbidden propagation of cancellation. We try to
           suspend ([Trigger.on_signal]) [k] and do a next iteration. If we can
           not suspend, the trigger was already signaled, so we must continue
           [k] with [None] (we don't propagate the possible cancellation). *)
        if not (Trigger.on_signal trigger waiter k resume) then
          let state = State.suspended_with k (Get None) in
          add_into_domain domain (Domain_task (prm, state))
    | false ->
        (* In that case, we must propagate the cancellation if [prm.state] has
           ended abnormally. We try to attach the trigger to the computation
           [prm.state]. Two situations are possible:
           - if we can attach the trigger, this means that the promise has not
             yet been cancelled/resolved. However, between attachment and
             suspension ([Trigger.on_signal]), this can be the case. Once
             suspended, we can be sure that [resume] will be called as soon as
             the state of our computation changes. Otherwise, we must continue
             [k] (and clean up our last attachment) with the current state of
             our promise.
           - if we can't attach the trigger, it means that either the promise
             has been resolved/cancelled or the trigger has been signalled. In
             these cases, we make sure that the trigger really has been
             signalled and we continue [k] with the state of the promise. *)
        if Computation.try_attach prm.state trigger then (
          if not (Trigger.on_signal trigger waiter k resume) then (
            Computation.detach prm.state trigger;
            let result = Computation.cancelled prm.state in
            let state = State.suspended_with k (Get result) in
            add_into_domain domain (Domain_task (prm, state))))
        else
          let () = Trigger.signal trigger in
          let result = Computation.cancelled prm.state in
          let state = State.suspended_with k (Get result) in
          add_into_domain domain (Domain_task (prm, state))

  let get_elt_into_domain ~uid (domain : domain) =
    let elts = ref [] in
    let fn = function
      | Domain_tick _ -> .
      | Domain_cancel _ | Domain_clean _ | Domain_signal _ | Domain_transfer _
        ->
          ()
      | (Domain_create _ | Domain_task _) as elt ->
          let (Pack prm) = promise_of_domain_elt elt in
          if Promise_uid.equal prm.uid uid then elts := elt :: !elts
    in
    Run_queue.iter_tasks fn domain.tasks;
    match !elts with
    | [] -> None
    | [ (Domain_create _ as elt) ] | [ (Domain_task _ as elt) ] -> Some elt
    | _elts -> assert false

  let signal_to_clean_children pool domain prm =
    match prm.parent with
    | None -> ()
    | Some (Pack parent) -> (
        let runner = Domain_uid.of_int (Stdlib.Domain.self () :> int) in
        miou_assert (Domain_uid.equal prm.runner runner);
        miou_assert (Domain_uid.equal domain.uid runner);
        match (Domain_uid.to_int parent.runner, Domain_uid.to_int runner) with
        | 0, 0 -> add_into_domain domain (Domain_clean (parent, prm))
        | 0, _ -> add_into_dom0 pool (Dom0_clean (parent, prm))
        | _, 0 -> miou_assert false
        | _ when Domain_uid.equal parent.runner runner ->
            add_into_domain domain (Domain_clean (parent, prm))
        | _ -> add_into_pool pool (Pool_clean (parent, prm)))

  let handle_signal ~signal domain prm state =
    Logs.debug (fun m ->
        m "[%a] handles signal (%d) %a and its continuation %a" Domain_uid.pp
          domain.uid signal Promise.pp prm State.pp state);
    let runner = Domain_uid.of_int (Stdlib.Domain.self () :> int) in
    miou_assert (Domain_uid.equal runner domain.uid);
    miou_assert (Domain_uid.equal prm.runner domain.uid);
    match state with
    | (State.Suspended _ | State.Unhandled _) as state ->
        add_into_domain domain (Domain_signal (prm, signal, state))
    | State.Finished (Error (exn, _bt)) ->
        Logs.err (fun m ->
            m "[%a] a signal handler raised an exception: %s" Domain_uid.pp
              domain.uid (Printexc.to_string exn))
    | State.Finished (Ok ()) -> ()

  let transfer_dom0_signals pool =
    if not (Queue.is_empty signals) then begin
      let elts = Queue.transfer signals in
      let f (Signal_retrieved (signal, fn)) =
        let handler = pool.handler in
        let prm = Promise.create ~forbid:true ~handler pool.dom0.uid in
        let state = State.make fn signal in
        let perform = perform pool pool.dom0 prm in
        (* NOTE(dinosaure): we consume {i free} effects here. *)
        let state = State.drain ~free ~perform state in
        add_into_domain pool.dom0 (Domain_signal (prm, signal, state))
      in
      Queue.iter ~f elts
    end

  let once pool domain = function
    | Domain_tick _ -> .
    | Domain_create (prm, fn) -> (
        match Computation.cancelled prm.state with
        | None ->
            Event.run_begin prm;
            let perform = perform pool domain prm in
            let fn () = prm.handler.Handler.handle fn in
            let state = State.make fn () in
            (* NOTE(dinosaure): we consume {i free} effects here. *)
            let state = State.drain ~free ~perform state in
            Event.run_end prm;
            handle pool domain prm state
        | Some (exn, bt) ->
            Logs.debug (fun m ->
                m "[%a] %a was cancelled" Domain_uid.pp domain.uid Promise.pp
                  prm);
            let state = State.pure (Error (exn, bt)) in
            Atomic.set prm.cleaned true;
            handle pool domain prm state)
    | Domain_task (prm, State.Suspended (k, Trigger.Await trigger)) ->
        Event.await prm;
        await pool domain prm trigger k
    | Domain_signal (prm, _signal, State.Suspended (k, Trigger.Await trigger))
      ->
        await pool domain prm trigger k
    | Domain_task (prm, state) -> (
        let perform = perform pool domain prm in
        match Computation.cancelled prm.state with
        | None ->
            (* It is normally safe to run our continuation here without someone
               else doing it. So we shouldn't get the
               [Continuation_already_resumed] exception. If we do, it's a
               violation of our rules, namely that only the domain in charge of
               the promise can continue the continuation [k]. *)
            Event.run_begin prm;
            let state = State.run ~quanta:domain.quanta ~free ~perform state in
            Event.run_end prm;
            handle pool domain prm state
        | Some (exn, bt) ->
            release_resources_in_flight domain prm state;
            let state = State.fail ~backtrace:bt ~exn state in
            if Miou_sequence.is_empty prm.children then begin
              Atomic.set prm.cleaned true;
              handle pool domain prm state
            end
            else add_into_domain domain (Domain_task (prm, state)))
    | Domain_clean (prm, child) -> clean_children ~self:prm child
    | Domain_transfer (prm, res, trigger) ->
        if Atomic.get prm.finalized then release_resource domain prm res
        else Miou_sequence.(add Left) prm.resources res;
        Trigger.signal trigger
    | Domain_signal (prm, signal, state) -> (
        miou_assert (Domain_uid.equal prm.runner (Domain_uid.of_int 0));
        miou_assert (Domain_uid.equal domain.uid (Domain_uid.of_int 0));
        let perform = perform pool domain prm in
        match Computation.cancelled prm.state with
        | None ->
            Event.run_begin prm;
            let state = State.run ~quanta:domain.quanta ~free ~perform state in
            Event.run_end prm;
            handle_signal ~signal domain prm state
        | Some (exn, bt) ->
            release_resources_in_flight domain prm state;
            let state = State.fail ~backtrace:bt ~exn state in
            handle_signal ~signal domain prm state)
    | Domain_cancel (prm, bt) as cancellation ->
        Logs.debug (fun m ->
            m "[%a] cancels computation %a" Domain_uid.pp domain.uid Promise.pp
              prm);
        ignore (Computation.try_cancel prm.state (Cancelled, bt));
        Logs.debug (fun m ->
            m "[%a] clean-up continuation of %a" Domain_uid.pp domain.uid
              Promise.pp prm);
        let () =
          match get_elt_into_domain domain ~uid:prm.uid with
          | Some (Domain_tick _) -> .
          | Some (Domain_create (prm', _)) ->
              miou_assert (Promise_uid.equal prm.uid prm'.uid);
              miou_assert (Domain_uid.equal prm.runner domain.uid);
              let state = State.pure (Error (Cancelled, bt)) in
              handle pool domain prm state
          | Some (Domain_task (prm', state)) ->
              miou_assert (Promise_uid.equal prm.uid prm'.uid);
              miou_assert (Domain_uid.equal prm.runner domain.uid);
              release_resources_in_flight domain prm' state;
              let state = State.fail ~backtrace:bt ~exn:Cancelled state in
              handle pool domain prm' state
          | Some (Domain_cancel _)
          | Some (Domain_clean _)
          | Some (Domain_transfer _)
          | Some (Domain_signal _)
          | None ->
              ()
        in
        Logs.debug (fun m ->
            m "[%a] clean-up children (%a) of %a" Domain_uid.pp domain.uid
              Promise.pp prm
              Fmt.(Dump.option Promise.pp_pack)
              prm.parent);
        if Miou_sequence.is_empty prm.children then begin
          signal_to_clean_children pool domain prm;
          Atomic.set prm.cleaned true
        end
        else add_into_domain domain cancellation

  let signal_system_events domain (Signal (trigger, prm)) =
    let runner = Domain_uid.of_int (Stdlib.Domain.self () :> int) in
    miou_assert (Domain_uid.equal runner domain.uid);
    miou_assert (Domain_uid.equal runner prm.runner);
    try Trigger.signal trigger
    with exn ->
      let bt = Printexc.get_raw_backtrace () in
      (* TODO(dinosaure): we actually loose [exn] (and replace it then by
         [Cancelled]). *)
      ignore (Computation.try_cancel prm.state (exn, bt));
      add_into_domain domain (Domain_cancel (prm, bt))

  let synchronize_dom0_tasks pool =
    transfer_dom0_tasks pool; transfer_dom0_signals pool

  let wakeup_dom0_if_needed pool =
    if not (Queue.is_empty signals) then
      let dom0 = Uid.of_int 0 in
      interrupt pool ~domain:dom0

  let list_empty = []

  let unblock_awaits_with_system_events pool (domain : domain) =
    if (Stdlib.Domain.self () :> int) = 0 then synchronize_dom0_tasks pool
    else wakeup_dom0_if_needed pool;
    let block = Run_queue.is_empty domain.tasks in
    let has_cancelled = Queue.is_empty domain.cancelled_syscalls = false in
    if block || has_cancelled || domain.credit <= 0 then begin
      domain.credit <- domain.budget;
      let cancelled =
        if has_cancelled then
          Queue.(to_list (transfer domain.cancelled_syscalls))
        else list_empty
      in
      let syscalls = domain.events.select ~block cancelled in
      List.iter (signal_system_events domain) syscalls
    end
    else domain.credit <- domain.credit - 1

  let system_events_suspended domain =
    (* NOTE(dinosaure): we consider a signal as a system event which can
       probably triggers the creation of new task (only on our [dom0]). *)
    match (domain.uid :> int) with
    | 0 -> Atomic.get domain.syscalls > 0 || not (Queue.is_empty signals)
    | _ -> Atomic.get domain.syscalls > 0

  let run_hooks domain =
    let apply ({ Miou_sequence.data= fn; _ } as node) =
      try fn ()
      with exn ->
        Logs.err (fun m ->
            m "[%a] a hook raised an exception: %s" Domain_uid.pp domain.uid
              (Printexc.to_string exn));
        Miou_sequence.remove node
    in
    Miou_sequence.iter_node ~f:apply domain.hooks

  let[@inline always] no_transfer pool =
    ((Stdlib.Domain.self () :> int) == 0 && Queue.is_empty pool.to_dom0)
    || (Stdlib.Domain.self () :> int) != 0

  let rec run pool (domain : domain) =
    run_hooks domain;
    match Run_queue.take domain.tasks with
    | exception Run_queue.Empty ->
        if system_events_suspended domain then
          unblock_awaits_with_system_events pool domain
        else if (domain.uid :> int) = 0 then
          (* NOTE(dinosaure): [dom0] has an empty run-queue and no pending
             syscall: [prm0] is waiting for completions coming from other
             domains. Without this branch, [run] returns immediately and the
             toplevel loop of [Miou.run] busy-waits at 100% CPU until a worker
             resolves what [prm0] awaits. Blocking into
             [events.select ~block:true] is safe here: every cross-domain
             completion goes through [add_into_dom0] which wakes [dom0] up with
             [events.interrupt] (so does the failure path of the pool).

             NOTE(dinosaure): Backends without a select function (pure
             [Miou.run]) keep the historical spinning behaviour for our tests. *)
          begin try unblock_awaits_with_system_events pool domain
          with No_select_provided -> ()
          end
    | elt ->
        once pool domain elt;
        if system_events_suspended domain then
          unblock_awaits_with_system_events pool domain;
        (* NOTE(dinosaure): we must care about this recursion. It's an hot-path
           to avoid [Mutex.lock]/[Mutex.unlock] on [Pool.worker] and continue
           the domain to do its main job. If:
           - our current domain still has some tasks to do
           - AND no tasks are pending in our pool
           - AND our pool can continue
           - AND if we are [dom0] and we don't have a special task transfer to
             perform (particularly those coming from signals).

           we can re-call [run]. *)
        if
          Run_queue.is_empty domain.tasks = false
          && Atomic.get pool.tasks_is_empty
          && Atomic.get pool.stop = false
          && no_transfer pool
        then run pool domain

  let self () =
    let { uid; _ } = Effect.perform Self_domain in
    uid

  let available () = List.length (Effect.perform Domains)
  let all () = Effect.perform Domains
end

module Clatch = struct
  type t = { mutex: Mutex.t; condition: Condition.t; mutable count: int }

  let create n =
    { mutex= Mutex.create (); condition= Condition.create (); count= n }

  let await t =
    let finally () = Mutex.unlock t.mutex in
    Mutex.lock t.mutex;
    Fun.protect ~finally @@ fun () ->
    while t.count > 0 do
      Condition.wait t.condition t.mutex
    done

  let count_down t =
    let finally () = Mutex.unlock t.mutex in
    Mutex.lock t.mutex;
    Fun.protect ~finally @@ fun () ->
    t.count <- t.count - 1;
    Condition.broadcast t.condition
end

module Pool = struct
  let one_task_for ~domain pool =
    let exception Yes in
    let f elt =
      let (Pack prm) = promise_of_pool_elt elt in
      if Domain_uid.equal prm.runner domain.uid then raise_notrace Yes
    in
    try
      Miou_sequence.iter ~f pool.tasks;
      false
    with Yes -> true

  let nothing_to_do (pool : pool) (domain : domain) =
    Run_queue.is_empty domain.tasks
    && one_task_for ~domain pool = false
    && Atomic.get domain.syscalls = 0

  let transfer_all_tasks (pool : pool) (domain : domain) =
    let nodes = ref [] in
    let f ({ Miou_sequence.data; _ } as node) =
      let (Pack prm) = promise_of_pool_elt data in
      if Domain_uid.equal prm.runner domain.uid then nodes := node :: !nodes
    in
    Miou_sequence.iter_node ~f pool.tasks;
    let f ({ Miou_sequence.data; _ } as node) =
      Miou_sequence.remove node;
      match data with
      | Pool_create (prm, fn) -> Domain_create (prm, fn)
      | Pool_cancel (prm, bt) -> Domain_cancel (prm, bt)
      | Pool_clean (prm, child) -> Domain_clean (prm, child)
      | Pool_transfer (prm, res, trigger) -> Domain_transfer (prm, res, trigger)
      | Pool_continue { prm; result; k } ->
          let state = State.suspended_with k (Get result) in
          Domain_task (prm, state)
    in
    let elts = List.map f !nodes in
    List.iter (Domain.add_into_domain domain) elts

  let worker pool domain =
    let exception Exit in
    try
      while true do
        Mutex.lock pool.mutex;
        while nothing_to_do pool domain && Atomic.get pool.stop == false do
          Condition.wait pool.condition_pending_work pool.mutex
        done;
        if Atomic.get pool.stop then raise_notrace Exit;
        transfer_all_tasks pool domain;
        Atomic.set pool.tasks_is_empty (Miou_sequence.is_empty pool.tasks);
        incr pool.working_counter;
        Mutex.unlock pool.mutex;
        Domain.run pool domain;
        Mutex.lock pool.mutex;
        decr pool.working_counter;
        if (not (Atomic.get pool.stop)) && Int.equal !(pool.working_counter) 0
        then Condition.signal pool.condition_all_idle;
        Mutex.unlock pool.mutex
      done
    with
    | Exit ->
        Logs.debug (fun m -> m "[%a] exits" Domain_uid.pp domain.uid);
        decr pool.domains_counter;
        Condition.signal pool.condition_all_idle;
        domain.events.finaliser ();
        Mutex.unlock pool.mutex
    | exn ->
        Logs.err (fun m ->
            m "[%a] stops with %S" Domain_uid.pp domain.uid
              (Printexc.to_string exn));
        Mutex.lock pool.mutex;
        Atomic.set pool.stop true;
        pool.fail := true;
        decr pool.domains_counter;
        (* NOTE(dinosaure): other domains (including [dom0]) can be waiting for
           a system event. We must re-wake them and notify them about an
           abnormal situation. *)
        let fn dom = dom.events.interrupt () in
        List.iter fn pool.domains;
        pool.dom0.events.interrupt ();
        Condition.broadcast pool.condition_pending_work;
        Condition.signal pool.condition_all_idle;
        domain.events.finaliser ();
        Mutex.unlock pool.mutex;
        reraise exn

  let wait pool =
    miou_assert (Atomic.get pool.stop = true);
    let exception Exit in
    try
      while true do
        Mutex.lock pool.mutex;
        if !(pool.domains_counter) > 0 then begin
          Condition.wait pool.condition_all_idle pool.mutex;
          Mutex.unlock pool.mutex
        end
        else raise_notrace Exit
      done
    with Exit -> Mutex.unlock pool.mutex

  let kill pool =
    miou_assert ((Stdlib.Domain.self () :> int) = 0);
    Mutex.lock pool.mutex;
    Atomic.set pool.stop true;
    (* NOTE(dinosaure): other domains can wait for a system event, we must interrupt
       them and notify them about an abnormal termination. *)
    let fn dom = dom.events.interrupt () in
    List.iter fn pool.domains;
    Logs.debug (fun m -> m "[%a] kills domain(s)" Domain_uid.pp pool.dom0.uid);
    Condition.broadcast pool.condition_pending_work;
    Mutex.unlock pool.mutex;
    Logs.debug (fun m -> m "[%a] waits domain(s)" Domain_uid.pp pool.dom0.uid);
    wait pool

  let number_of_domains () =
    max 0 (Stdlib.Domain.recommended_domain_count () - 1)

  let create ?(quanta = 1) ?poll ~dom0
      ?domains:(domains_counter = number_of_domains ()) ~events
      ?(handler = Handler.none) () =
    let pool =
      {
        tasks= Miou_sequence.create ()
      ; mutex= Mutex.create ()
      ; condition_pending_work= Condition.create ()
      ; condition_all_idle= Condition.create ()
      ; stop= Atomic.make false
      ; fail= ref false
      ; working_counter= ref 0
      ; domains_counter= ref domains_counter
      ; domains= []
      ; dom0
      ; to_dom0= Queue.create ()
      ; tasks_is_empty= Atomic.make true
      ; handler
      }
    in
    let clatch = Clatch.create domains_counter in
    let domains = Queue.create () in
    let spawn () =
      Stdlib.Domain.spawn @@ fun () ->
      let runner = Domain_uid.of_int (Stdlib.Domain.self () :> int) in
      let domain = Domain.create ~quanta ?poll ~events dom0.g runner in
      Queue.enqueue domains domain;
      Logs.debug (fun m -> m "spawn the domain [%a]" Domain_uid.pp runner);
      Clatch.count_down clatch;
      Clatch.await clatch;
      worker { pool with domains= Queue.to_list domains } domain
    in
    let vs = List.init domains_counter (Fun.const ()) in
    let vs = List.map spawn vs in
    Clatch.await clatch;
    ({ pool with domains= Queue.to_list domains }, vs)
end

module Ownership = struct
  type t = resource

  let create ~finally:finaliser value =
    Resource { uid= Resource_uid.gen (); value; finaliser }

  let check (Resource { uid; _ } as res) =
    let (Pack self) = Effect.perform Self in
    Logs.debug (fun m ->
        m "[%a] checks if [%a] is owned by %a" Domain_uid.pp self.runner
          Resource_uid.pp uid Promise.pp self);
    let equal (Resource { uid= uid'; _ }) = Resource_uid.equal uid uid' in
    if Miou_sequence.exists equal self.resources = false then begin
      Event.not_owner self res; raise Not_owner
    end

  let own (Resource { uid; _ } as res) =
    let (Pack self) = Effect.perform Self in
    Logs.debug (fun m ->
        m "[%a] adds [%a] into %a" Domain_uid.pp self.runner Resource_uid.pp uid
          Promise.pp self);
    let equal (Resource { uid= uid'; _ }) = Resource_uid.equal uid uid' in
    if Miou_sequence.exists equal self.resources then
      invalid_arg "The current promise already holds the resource given"
    else begin
      Event.attach ~prm:self res;
      Miou_sequence.(add Left) self.resources res
    end

  exception Found_resource of resource Miou_sequence.node

  let disown (Resource { uid; _ } as res) =
    let (Pack self) = Effect.perform Self in
    let equal (Resource { uid= uid'; _ }) = Resource_uid.equal uid uid' in
    try
      let f ({ Miou_sequence.data; _ } as node) =
        if equal data then raise_notrace (Found_resource node)
      in
      Miou_sequence.iter_node ~f self.resources;
      Event.not_owner self res;
      raise Not_owner
    with Found_resource node ->
      Event.detach ~prm:self node.Miou_sequence.data;
      Miou_sequence.remove node

  let release (Resource { uid; finaliser; value } as res) =
    let (Pack self) = Effect.perform Self in
    (* NOTE(dinosaure): [Effect.perform Self] can set the state of the current
       task to a continuation which will execute [finaliser] **or** into an
       error case because someone tried to cancel the current task.

       In the last case, the [finaliser] is **already** called by Miou and the
       rest of this function is not executed. In the happy-path case and in the
       cancellation. *)
    let equal (Resource { uid= uid'; _ }) = Resource_uid.equal uid uid' in
    try
      let f ({ Miou_sequence.data; _ } as node) =
        if equal data then raise_notrace (Found_resource node)
      in
      Miou_sequence.iter_node ~f self.resources;
      Event.not_owner self res;
      raise Not_owner
    with Found_resource node ->
      finaliser value;
      Event.detach ~prm:self node.Miou_sequence.data;
      Miou_sequence.remove node

  let transfer (Resource { uid; _ } as res) =
    let (Pack self) = Effect.perform Self in
    if Option.is_none self.parent then
      invalid_arg
        "The current promise has no parent, so it is impossible to transfer a \
         resource";
    let equal (Resource { uid= uid'; _ }) = Resource_uid.equal uid uid' in
    try
      let f ({ Miou_sequence.data; _ } as node) =
        if equal data then raise_notrace (Found_resource node)
      in
      Miou_sequence.iter_node ~f self.resources;
      Event.not_owner self res;
      raise Not_owner
    with Found_resource node -> (
      Logs.debug (fun m ->
          m "[%a] transfers the resource [%a]" Domain_uid.pp self.runner
            Resource_uid.pp uid);
      let (Pack parent) = Option.get self.parent in
      if Domain_uid.equal self.runner parent.runner then
        let () = Miou_sequence.(add Left) parent.resources res in
        Miou_sequence.remove node
      else
        let trigger = Effect.perform (Transfer res) in
        match Trigger.await trigger with
        | None -> Miou_sequence.remove node
        | Some (exn, bt) -> Printexc.raise_with_backtrace exn bt
        | exception _ -> Miou_sequence.remove node)
end

type 'a orphans = {
    orphans: 'a t Miou_sequence.t
  ; finished: ('a t Miou_sequence.node * 'a t) Queue.t
  ; owner: Promise_uid.t option Atomic.t
  ; length: int Atomic.t
}

let watch v node prm =
  let push _ v (node, prm) =
    (* NOTE(dinosaure): [Miou.take] has a side-effect where we
       [Miou_sequence.remove] a node and let the user to be responsible for the
       task extracted. In such situation, [node] is not active anymore and we
       should not add it into our [finished] queue. *)
    if node.Miou_sequence.active then Queue.enqueue v.finished (node, prm)
  in
  let t = Trigger.create () in
  if Trigger.on_signal t v (node, prm) push then
    begin if not (Computation.try_attach prm.state t) then
      Queue.enqueue v.finished (node, prm)
    end
  else Queue.enqueue v.finished (node, prm)

let rec add_into_orphans : type a.
    ?backoff:Backoff.t -> self:'x t -> a t -> a orphans -> unit =
 fun ?(backoff = Backoff.default) ~self prm
     ({ orphans; owner; length; _ } as v) ->
  match Atomic.get owner with
  | None ->
      if Atomic.compare_and_set owner None (Some self.uid) then begin
        let node = Miou_sequence.(add_into Left) orphans prm in
        Atomic.incr length; watch v node prm
      end
      else add_into_orphans ~backoff:(Backoff.once backoff) ~self prm v
  | Some uid ->
      if Promise_uid.equal uid self.uid then begin
        let node = Miou_sequence.(add_into Left) orphans prm in
        Atomic.incr length; watch v node prm
      end
      else invalid_arg "The given orphans is owned by another promise"

let location () =
  if not Trace.enabled then None
  else
    let bt = Printexc.get_callstack 10 in
    let ( let* ) = Option.bind in
    let* slots = Printexc.backtrace_slots bt in
    let* { Printexc.filename; line_number; _ } =
      Printexc.Slot.location slots.(2)
    in
    Some (filename, line_number)

let async ?loc ?(give = []) ?orphans ?handler fn =
  let loc = match loc with Some loc -> Some loc | None -> location () in
  let (Pack self) = Effect.perform Self in
  let eff =
    Spawn { ty= Concurrent; forbid= false; resources= give; handler; fn }
  in
  let prm = Effect.perform eff in
  Option.iter (add_into_orphans ~self prm) orphans;
  Option.iter (Event.location prm) loc;
  Logs.debug (fun m -> m "%a spawned" Promise.pp prm);
  prm

let call ?pin ?(give = []) ?orphans ?handler fn =
  let domains = Effect.perform Domains in
  if domains = [] then raise No_domain_available;
  let loc = location () in
  let (Pack self) = Effect.perform Self in
  let runner =
    match pin with
    | Some runner ->
        if
          Domain_uid.equal self.runner runner
          || not (List.exists (Domain_uid.equal runner) domains)
        then
          Fmt.invalid_arg
            "The given domain to pin your task does not exist or is the actual \
             domain";
        runner
    | None -> (
        let g = Effect.perform Random in
        match
          List.filter (Fun.negate (Domain_uid.equal self.runner)) domains
        with
        | [] -> raise No_domain_available
        | lst -> List.nth lst (Random.State.int g (List.length lst)))
  in
  let eff =
    Spawn { ty= Parallel runner; forbid= false; resources= give; handler; fn }
  in
  let prm = Effect.perform eff in
  Option.iter (add_into_orphans ~self prm) orphans;
  Option.iter (Event.location prm) loc;
  prm

let await prm =
  let (Pack self) = Effect.perform Self in
  Logs.debug (fun m -> m "%a await %a" Promise.pp self Promise.pp prm);
  let some (Pack parent) = Promise_uid.equal self.uid parent.uid in
  if not (Option.fold ~none:false ~some prm.parent) then begin
    Event.not_a_child ~self prm;
    raise_notrace Not_a_child
  end;
  let finally () = clean_children ~self prm in
  Fun.protect ~finally @@ fun () ->
  match Computation.await prm.state with
  | Ok _ as value -> Option.fold ~none:value ~some:Result.error prm.cancelled
  | Error (exn, bt) ->
      let runner = Domain_uid.of_int (Stdlib.Domain.self () :> int) in
      Logs.debug (fun m ->
          m "[%a] %a was cancelled" Domain_uid.pp runner Promise.pp prm);
      if Option.is_none prm.cancelled then prm.cancelled <- Some (exn, bt);
      Error (Option.get prm.cancelled)

let await_exn prm =
  match await prm with
  | Ok value -> value
  | Error (exn, bt) -> Printexc.raise_with_backtrace exn bt

let await prm = await prm |> Result.map_error fst

let await_one prms =
  if prms = [] then invalid_arg "Miou.await_one";
  let loc = location () in
  let (Pack self) = Effect.perform Self in
  let g = Effect.perform Random in
  let some (Pack parent) = Promise_uid.equal self.uid parent.uid in
  let is_a_child prm = Option.fold ~none:false ~some prm.parent in
  if not (List.for_all is_a_child prms) then begin
    List.iter
      (fun prm -> if not (is_a_child prm) then Event.not_a_child ~self prm)
      prms;
    raise_notrace Not_a_child
  end;
  let c = Computation.create () in
  let choose =
    Computation.try_capture c @@ fun () ->
    let t = Trigger.create () in
    let take_one_and_detach_rest unattached attached =
      List.iter (fun prm -> Computation.detach prm.state t) attached;
      let _, terminated =
        List.partition Promise.is_running (attached @ unattached)
      in
      let filter prm =
        if Result.is_ok (Option.get (Computation.peek prm.state)) then
          Either.Left prm
        else Either.Right prm
      in
      let result, prm =
        match List.partition_map filter terminated with
        | [], prms | prms, _ ->
            let n = Random.State.int g (List.length prms) in
            let prm = List.nth prms n in
            (Computation.await prm.state, prm)
      in
      clean_children ~self prm; result
    in
    let rec try_attach_all attached = function
      | prm :: prms ->
          let attached = prm :: attached in
          if Computation.try_attach prm.state t then
            try_attach_all attached prms
          else take_one_and_detach_rest prms attached
      | [] -> (
          match Trigger.await t with
          | Some (exn, bt) ->
              List.iter (fun prm -> Computation.detach prm.state t) attached;
              Error (exn, bt)
          | None -> take_one_and_detach_rest [] prms)
    in
    try_attach_all [] prms
  in
  let prm = async ?loc choose in
  miou_assert (await_exn prm);
  match Computation.await_exn c with
  | Ok value -> Ok value
  | Error (exn, _bt) -> Error exn
  | exception _exn -> assert false

let cancel ~self ~backtrace:bt prm =
  let finally () = clean_children ~self prm in
  Fun.protect ~finally @@ fun () -> Effect.perform (Cancel (bt, prm))

let await_first prms =
  if prms = [] then invalid_arg "Miou.await_first";
  let loc = location () in
  let (Pack self) = Effect.perform Self in
  let g = Effect.perform Random in
  let some (Pack parent) = Promise_uid.equal self.uid parent.uid in
  let is_a_child prm = Option.fold ~none:false ~some prm.parent in
  let bt = Printexc.get_callstack max_int in
  if not (List.for_all is_a_child prms) then begin
    List.iter
      (fun prm -> if not (is_a_child prm) then Event.not_a_child ~self prm)
      prms;
    raise_notrace Not_a_child
  end;
  let c = Computation.create () in
  let choose =
    Computation.try_capture c @@ fun () ->
    let t = Trigger.create () in
    let take_one_and_cancel_rest unattached attached =
      List.iter (fun prm -> Computation.detach prm.state t) attached;
      let in_progress, terminated =
        List.partition Promise.is_running (attached @ unattached)
      in
      List.iter (cancel ~self ~backtrace:bt) in_progress;
      let filter prm =
        if Result.is_ok (Option.get (Computation.peek prm.state)) then
          Either.Left prm
        else Either.Right prm
      in
      let result, prm =
        match List.partition_map filter terminated with
        | [], prms ->
            Logs.debug (fun m ->
                m "[%a] only cancelled tasks are done" Domain_uid.pp self.runner);
            let n = Random.State.int g (List.length prms) in
            let prm = List.nth prms n in
            (Computation.await prm.state, prm)
        | prms, _ ->
            Logs.debug (fun m ->
                m "[%a] few tasks are completed" Domain_uid.pp self.runner);
            let n = Random.State.int g (List.length prms) in
            let prm = List.nth prms n in
            (Computation.await prm.state, prm)
      in
      let exclude (prm' : _ t) =
        if Promise_uid.equal prm.uid prm'.uid = false then
          cancel ~self ~backtrace:bt prm'
      in
      List.iter exclude terminated;
      clean_children ~self prm;
      result
    in
    let rec try_attach_all attached = function
      | prm :: prms ->
          let attached = prm :: attached in
          if Computation.try_attach prm.state t then
            try_attach_all attached prms
          else take_one_and_cancel_rest prms attached
      | [] -> (
          match Trigger.await t with
          | Some (exn, bt) ->
              List.iter (fun prm -> Computation.detach prm.state t) attached;
              Error (exn, bt)
          | None ->
              Logs.debug (fun m ->
                  m "[%a] one promise finished" Promise.pp self);
              take_one_and_cancel_rest [] prms)
    in
    try_attach_all [] prms
  in
  let prm = async ?loc choose in
  miou_assert (await_exn prm);
  match Computation.await_exn c with
  | Ok value -> Ok value
  | Error (exn, _bt) -> Error exn
  | exception _exn -> assert false

let cancel prm =
  let (Pack self) = Effect.perform Self in
  let some (Pack parent) = Promise_uid.equal self.uid parent.uid in
  if not (Option.fold ~none:false ~some prm.parent) then
    raise_notrace Not_a_child;
  let bt = Printexc.get_callstack max_int in
  let finally () = clean_children ~self prm in
  Fun.protect ~finally @@ fun () ->
  Effect.perform (Cancel (bt, prm));
  prm.cancelled <- Some (Cancelled, bt)

let await_all prms =
  let prms = List.rev_map (fun prm -> await prm) prms in
  List.rev prms

let async ?give ?orphans ?handler fn =
  let loc = location () in
  async ?loc ?give ?orphans ?handler fn

let parallel fn tasks =
  let loc = location () in
  let runner = Domain_uid.of_int (Stdlib.Domain.self () :> int) in
  let domains = Effect.perform Domains in
  let domains = List.filter (Fun.negate (Domain_uid.equal runner)) domains in
  let spawn runner fn v =
    let fn () = fn v and handler = None and resources = [] and forbid = false in
    let eff = Spawn { ty= Parallel runner; forbid; resources; handler; fn } in
    let prm = Effect.perform eff in
    Option.iter (Event.location prm) loc;
    prm
  in
  if domains = [] then raise No_domain_available;
  let rec go rr prms tasks =
    match (tasks, rr) with
    | [], _ -> List.rev (await_all prms)
    | v :: rest, [ runner ] ->
        let prm = spawn runner fn v in
        go domains (prm :: prms) rest
    | v :: rest, runner :: domains ->
        let prm = spawn runner fn v in
        go domains (prm :: prms) rest
    | _, [] -> assert false
  in
  go domains [] tasks

let yield () = Effect.perform Yield

let syscall ?name () =
  let uid = Syscall_uid.gen () in
  let trigger = Trigger.create () in
  let (Pack self) = Effect.perform Self in
  let runner = Domain_uid.of_int (Stdlib.Domain.self () :> int) in
  let domain = Effect.perform Self_domain in
  miou_assert (Domain_uid.equal runner domain.uid);
  miou_assert (Domain_uid.equal runner self.runner);
  let name = Option.value ~default:(string_of_int (uid :> int)) name in
  Syscall (name, uid, trigger, self)

let suspend ?(fn = ignore) (Syscall (name, uid, trigger, prm)) =
  let domain = Effect.perform Self_domain in
  let (Pack self) = Effect.perform Self in
  if Promise_uid.equal self.uid prm.uid = false then
    invalid_arg "This syscall does not belong to the current promise";
  let runner' = Domain_uid.of_int (Stdlib.Domain.self () :> int) in
  (* wait until all our tasks are completed (normal termination) *)
  miou_assert (Domain_uid.equal domain.uid runner');
  if Domain_uid.equal prm.runner runner' = false then
    invalid_arg "This syscall does not belong to the current domain";
  match fn () with
  | () ->
      Atomic.incr domain.syscalls;
      (* [Trigger.await] gives an opportunity to the scheduler to cancel the current
       continuation. Indeed, we produce a [(State.error, 'a) continuation] and the
       parent can actually cancel our current promise. In that case, the domain
       will clean our continuation with [discontinue_with]. Even if the scheduler
       wants to cancel/clean our continuation, the finaliser [finally] will be
       executed in **any** cases. *)
      let finally () =
        Event.continue self name;
        Atomic.decr domain.syscalls
      in
      Fun.protect ~finally @@ fun () ->
      begin
        Event.suspend self name;
        match Trigger.await trigger with
        | None -> miou_assert (Trigger.is_signaled trigger)
        | Some (exn, bt) ->
            Queue.enqueue domain.cancelled_syscalls uid;
            Printexc.raise_with_backtrace exn bt
        | exception exn ->
            let bt = Printexc.get_raw_backtrace () in
            Queue.enqueue domain.cancelled_syscalls uid;
            Printexc.raise_with_backtrace exn bt
      end
  | exception exn ->
      let bt = Printexc.get_raw_backtrace () in
      Queue.enqueue domain.cancelled_syscalls uid;
      Printexc.raise_with_backtrace exn bt

let signal (Syscall (_name, _uid, trigger, prm)) =
  let runner' = Domain_uid.of_int (Stdlib.Domain.self () :> int) in
  if Domain_uid.equal prm.runner runner' = false then
    invalid_arg "This syscall does not belong to the current domain.";
  Signal (trigger, prm)

let uid (Syscall (_, uid, _, _)) = uid

let orphans () =
  {
    orphans= Miou_sequence.create ()
  ; finished= Queue.create ()
  ; owner= Atomic.make None
  ; length= Atomic.make 0
  }

let length orphans = Atomic.get orphans.length

let rec acquire_orphans ?(backoff = Backoff.default) ~(self : _ t)
    ({ owner; _ } as v) =
  match Atomic.get owner with
  | None ->
      if not (Atomic.compare_and_set owner None (Some self.uid)) then
        acquire_orphans ~backoff:(Backoff.once backoff) ~self v
  | Some uid ->
      if not (Promise_uid.equal self.uid uid) then
        invalid_arg "The given orphans is owned by another promise"

let care : type a. a orphans -> a t option option =
 fun ({ orphans; length; finished; _ } as v) ->
  let (Pack self) = Effect.perform Self in
  acquire_orphans ~self v;
  (* NOTE(dinosaure): [orphans] is our source of trust and **after**
     [acquire_orphans], we are sure that only one domain manipulate it.
     [finished] can be manipulated by multiple domains but it's an atomic queue.
     If [orphans] is empty, we can drop everything and just return [None]
     ([orphans] does not have any pending promises). If not, we try to dequeue
     [finished] and see the state of the actual node returned, it's related to
     the internal of [Miou_sequence], if [active = false], the node was already
     removed (and returned): we can retry. *)
  let rec go () =
    if Miou_sequence.is_empty orphans then begin
      if not (Queue.is_empty finished) then Queue.drop ~f:ignore finished;
      None
    end
    else
      match Queue.dequeue finished with
      | exception Queue.Empty -> Some None
      | node, prm ->
          if node.Miou_sequence.active then begin
            Miou_sequence.remove node; Atomic.decr length; Some (Some prm)
          end
          else go ()
  in
  go ()

(* NOTE(dinosaure): [forget] is like a Garbage Collector on our [finished]
   queue. When we use [Miou.take] (or even [Miou.get]), we extract promises
   from our orphan but they still can populate our [finished]. So we need to
   clean-up a bit our atomic queue:
   1) by removing inactive head promises
   2) by removing all inactive promises if [finished] starts to be bigger than
      [orphans.length] (it's an heuristic)
*)
let forget { finished; length; _ } =
  let is_active (node, _) = node.Miou_sequence.active in
  let rec clean_up () =
    match Queue.peek finished with
    | exception Queue.Empty -> ()
    | elt when is_active elt -> ()
    | _ ->
        ignore (Queue.dequeue finished);
        clean_up ()
  in
  clean_up ();
  if Queue.length finished > 2 * Atomic.get length then
    let f elt = if is_active elt then Queue.enqueue finished elt in
    Queue.drop ~f finished

let take ({ orphans; length; _ } as v) =
  let (Pack self) = Effect.perform Self in
  acquire_orphans ~self v;
  if Miou_sequence.is_empty orphans then None
  else
    let prm = Miou_sequence.(take Left) orphans in
    Atomic.decr length; forget v; Some prm

let get : type a. a orphans -> (a, exn) result option =
 fun ({ orphans; length; _ } as v) ->
  let (Pack self) = Effect.perform Self in
  acquire_orphans ~self v;
  let g = Effect.perform Random in
  if Miou_sequence.is_empty orphans then None
  else begin
    (* NOTE(dinosaure): as [await_one]. *)
    let nodes = ref [] in
    Miou_sequence.iter_node ~f:(fun node -> nodes := node :: !nodes) orphans;
    let nodes = !nodes in
    (* NOTE(dinosaure): snapshot of [nodes] which is safe. Only one promise can
       manipulate our [orphans]. *)
    let c = Computation.create () in
    let choose =
      Computation.try_capture c @@ fun () ->
      let t = Trigger.create () in
      let prm_of node = Miou_sequence.data node in
      let take_one_and_detach_rest unattached attached =
        List.iter
          (fun node -> Computation.detach (prm_of node).state t)
          attached;
        let _, terminated =
          List.partition
            (fun node -> Promise.is_running (prm_of node))
            (attached @ unattached)
        in
        let filter node =
          if Result.is_ok (Option.get (Computation.peek (prm_of node).state))
          then Either.Left node
          else Either.Right node
        in
        let result, node =
          match List.partition_map filter terminated with
          | [], nodes | nodes, _ ->
              let n = Random.State.int g (List.length nodes) in
              let node = List.nth nodes n in
              (Computation.await (prm_of node).state, node)
        in
        let prm = prm_of node in
        Miou_sequence.remove node;
        Atomic.decr length;
        forget v;
        clean_children ~self prm;
        result
      in
      let rec try_attach_all attached = function
        | node :: nodes ->
            let attached = node :: attached in
            if Computation.try_attach (prm_of node).state t then
              try_attach_all attached nodes
            else take_one_and_detach_rest nodes attached
        | [] -> (
            match Trigger.await t with
            | Some (exn, bt) ->
                List.iter
                  (fun node -> Computation.detach (prm_of node).state t)
                  attached;
                Error (exn, bt)
            | None -> take_one_and_detach_rest [] nodes)
      in
      try_attach_all [] nodes
    in
    let prm = async choose in
    miou_assert (await_exn prm);
    match Computation.await_exn c with
    | Ok value -> Some (Ok value)
    | Error (exn, _bt) -> Some (Error exn)
    | exception _exn -> assert false
  end

module Hook = struct
  type t = { uid: Domain.Uid.t; node: (unit -> unit) Miou_sequence.node }

  let add fn =
    let domain = Effect.perform Self_domain in
    Miou_sequence.(add Left) domain.hooks fn;
    let node = Miou_sequence.(peek_node Left) domain.hooks in
    { uid= domain.uid; node }

  let remove hook =
    let domain = Effect.perform Self_domain in
    if Domain.Uid.equal domain.uid hook.uid then Miou_sequence.remove hook.node
    else invalid_arg "The hook does not belong into the current domain"
end

let quanta =
  match Sys.getenv_opt "MIOU_QUANTA" with
  | Some str ->
      let n = try int_of_string str with _ -> 1 in
      Int.max 1 n
  | None -> 1

let poll =
  match Sys.getenv_opt "MIOU_POLL" with
  | Some str ->
      let n = try int_of_string str with _ -> 0 in
      Int.max 0 n
  | None -> 0

let domains =
  match Sys.getenv_opt "MIOU_DOMAINS" with
  | Some str ->
      let n = try int_of_string str with _ -> Pool.number_of_domains () in
      Int.max 0 n
  | None -> Pool.number_of_domains ()

let error_select =
  "Your program is waiting for a system event when you are using Miou.run \
   (which does not handle system events). You should use Miou_unix.run if you \
   use functions proposed by the Miou_unix module or use your own run function \
   associated with your suspensions."

let () =
  Printexc.register_printer @@ function
  | No_select_provided -> Some error_select
  | _ -> None

let dummy_events =
  let select ~block:_ _ = raise No_select_provided in
  { select; interrupt= Fun.const (); finaliser= Fun.const () }

let sys_signal signal = function
  | (Sys.Signal_default | Sys.Signal_ignore) as behavior ->
      Sys.signal signal behavior
  | Sys.Signal_handle fn ->
      let fn signal =
        Logs.debug (fun m ->
            m "[%d] got a signal %d" (Stdlib.Domain.self () :> int) signal);
        Queue.enqueue signals (Signal_retrieved (signal, fn));
        if (Stdlib.Domain.self () :> int) <> 0 then Atomic.get dom0_interrupt ()
      in
      Sys.signal signal (Signal_handle fn)

let run ?(quanta = quanta) ?(poll = poll) ?(g = Random.State.make_self_init ())
    ?(domains = domains) ?(events = Fun.const dummy_events) ?handler fn =
  Promise_uid.reset ();
  let dom0 = Domain_uid.of_int 0 in
  let dom0 = Domain.create ~quanta ~poll ~events g dom0 in
  (* NOTE(dinosaure): set [dom0_interrupt] used by [sys_signal] to be able to
     wake-up [dom0] if it is on the sleeping mode and when we retrieve a signal
     on another domain. *)
  Atomic.set dom0_interrupt dom0.events.interrupt;
  let prm0 = Promise.create ~forbid:false ?handler dom0.uid in
  Domain.add_into_domain dom0 (Domain_create (prm0, fn));
  let pool, domains =
    Pool.create ~quanta ~poll ~dom0 ~domains ~events ?handler ()
  in
  let result =
    try
      while Computation.is_running prm0.state && !(pool.fail) = false do
        transfer_dom0_tasks pool;
        Domain.transfer_dom0_signals pool;
        Domain.run pool dom0
      done;
      if not !(pool.fail) then Option.get (Computation.peek prm0.state)
      else Error (Failure "A domain failed", Printexc.get_callstack max_int)
    with exn ->
      Logs.err (fun m ->
          m "[%a] failed with %S" Domain_uid.pp dom0.uid
            (Printexc.to_string exn));
      let bt = Printexc.get_raw_backtrace () in
      Error (exn, bt)
  in
  Pool.kill pool;
  Atomic.set dom0_interrupt ignore;
  dom0.events.finaliser ();
  List.iter Stdlib.Domain.join domains;
  match result with
  | Ok value -> value
  | Error (exn, bt) -> Printexc.raise_with_backtrace exn bt

let[@tail_mod_cons] rec drop_first_or_not_found x' = function
  | [] -> raise_notrace Not_found
  | x :: xs -> if x == x' then xs else x :: drop_first_or_not_found x' xs

(* NOTE(dinosaure): about Mutex and Condition, we must clean these resources,
   especially when the cancellation operates. Miou offers a last shot when a
   task is cancelled to clean everything. We provide something like
   [Fun.protect] to trigger the cancellation and run a last function which
   should clean everything. [finally] operates in any case and informs us if the
   task was cancelled or not. [on_cancellation] operates only if the task is
   cancelled. This is where we should clean everything.

   [finally] and [on_cancellation] should not perform an effect when the
   cancellation operates. An effect suspends the task and Miou will not give you
   an opportunity to continue (because we want to delete the task). Also,
   [finally] and [on_cancellation] should not raise an exception. As
   [Fun.protect], [Finally_raised] is used instead of. *)
exception On_cancellation_raised of exn

let () =
  Printexc.register_printer @@ function
  | On_cancellation_raised exn ->
      Some ("Miou.On_cancellation_raised: " ^ Printexc.to_string exn)
  | _ -> None

let protect ~on_cancellation ~finally fn =
  let self = try Some (Effect.perform Self) with _exn -> None in
  let some (Pack self) = Option.is_some (Computation.cancelled self.state) in
  let is_cancelled () = Option.fold ~none:false ~some self in
  let finally_no_exn ~cancelled =
    try finally ~cancelled
    with exn ->
      let bt = Printexc.get_raw_backtrace () in
      Printexc.raise_with_backtrace (Fun.Finally_raised exn) bt
  in
  let on_cancellation_no_exn () =
    try on_cancellation ()
    with exn ->
      let bt = Printexc.get_raw_backtrace () in
      Printexc.raise_with_backtrace (On_cancellation_raised exn) bt
  in
  let terminate () =
    match is_cancelled () with
    | false as cancelled -> finally_no_exn ~cancelled
    | true as cancelled ->
        begin try on_cancellation_no_exn (); finally_no_exn ~cancelled
        with exn ->
          Logs.err (fun m ->
              m "A cancelled task raised while cleaning up: %s"
                (Printexc.to_string exn));
          reraise exn
        end
  in
  match fn () with
  | result -> terminate (); result
  | exception exn ->
      let bt = Printexc.get_raw_backtrace () in
      terminate ();
      Printexc.raise_with_backtrace exn bt

module Mutex = struct
  type 'a value = { trigger: Trigger.t; prm: 'a t option }
  type entry = Entry : 'a value -> entry [@@unboxed]

  type state =
    | Unlocked
    | Locked : { prm: _ t option; head: entry list; tail: entry list } -> state

  let[@inline never] not_owner () = raise (Sys_error "Mutex: not owner")
  let[@inline never] unlocked () = raise (Sys_error "Mutex: unlocked")
  let[@inline never] owner () = raise (Sys_error "Mutex: owner")
  let create () = Atomic.make Unlocked
  let locked_nothing = Locked { prm= None; head= []; tail= [] }

  let rec unlock_as t (self : _ t option) backoff =
    match Atomic.get t with
    | Unlocked -> unlocked ()
    | Locked r as seen ->
        let is_owner =
          match (self, r.prm) with
          | None, _ | _, None -> true
          | Some a, Some b -> Promise_uid.equal a.uid b.uid
        in
        if is_owner then
          begin match r.head with
          | Entry { trigger; prm } :: rest ->
              let after = Locked { r with prm; head= rest } in
              transfer_as t self seen after trigger backoff
          | [] ->
              begin match List.rev r.tail with
              | Entry { trigger; prm } :: rest ->
                  let after = Locked { prm; head= rest; tail= [] } in
                  transfer_as t self seen after trigger backoff
              | [] ->
                  if not (Atomic.compare_and_set t seen Unlocked) then
                    unlock_as t self (Backoff.once backoff)
              end
          end
        else not_owner ()

  and transfer_as t self seen after trigger backoff =
    if Atomic.compare_and_set t seen after then Trigger.signal trigger
    else unlock_as t self (Backoff.once backoff)

  let[@inline] unlock t =
    try
      let (Pack self) = Effect.perform Self in
      unlock_as t (Some self) Backoff.default
    with Effect.Unhandled Self -> unlock_as t None Backoff.default

  let rec cleanup_as t (Entry value as entry) backoff =
    match Atomic.get t with
    | Locked r as seen ->
        let is_equal =
          match (r.prm, value.prm) with
          | None, None -> true
          | Some a, Some b -> Promise_uid.equal a.uid b.uid
          | _ -> false
        in
        if is_equal then unlock_as t value.prm backoff
        else if r.head != [] then
          match drop_first_or_not_found entry r.head with
          | head ->
              let after = Locked { r with head } in
              cancel_as t entry seen after backoff
          | exception Not_found ->
              let tail = drop_first_or_not_found entry r.tail in
              let after = Locked { r with tail } in
              cancel_as t entry seen after backoff
        else
          let tail = drop_first_or_not_found entry r.tail in
          let after = Locked { r with tail } in
          cancel_as t entry seen after backoff
    | Unlocked -> unlocked ()

  and cancel_as t entry seen after backoff =
    if not (Atomic.compare_and_set t seen after) then
      cleanup_as t entry (Backoff.once backoff)

  let rec lock_as t self backoff =
    match Atomic.get t with
    | Unlocked as seen ->
        let after =
          match self with
          | None -> locked_nothing
          | Some _ -> Locked { prm= self; head= []; tail= [] }
        in
        if not (Atomic.compare_and_set t seen after) then
          lock_as t self (Backoff.once backoff)
    | Locked r as seen ->
        let trigger = Trigger.create () in
        let entry =
          match (self, r.prm) with
          | _, None -> Entry { trigger; prm= None }
          | None, Some prm ->
              let (Pack self) = Effect.perform Self in
              if Promise_uid.equal self.uid prm.uid = false then
                Entry { trigger; prm= Some self }
              else owner ()
          | Some self, Some prm ->
              if Promise_uid.equal self.uid prm.uid = false then
                Entry { trigger; prm= Some self }
              else owner ()
        in
        let after =
          if r.head == [] then
            Locked { r with head= List.rev_append r.tail [ entry ]; tail= [] }
          else Locked { r with tail= entry :: r.tail }
        in
        if Atomic.compare_and_set t seen after then begin
          let on_cancellation () = cleanup_as t entry Backoff.default in
          let finally ~cancelled:_ = () in
          protect ~on_cancellation ~finally @@ fun () ->
          ignore (Trigger.await trigger)
        end
        else lock_as t self (Backoff.once backoff)

  let[@inline] lock t =
    try
      let (Pack self) = Effect.perform Self in
      lock_as t (Some self) Backoff.default
    with Effect.Unhandled Self -> lock_as t None Backoff.default

  let try_lock t =
    try
      let (Pack prm) = Effect.perform Self in
      Atomic.compare_and_set t Unlocked
        (Locked { prm= Some prm; head= []; tail= [] })
    with Effect.Unhandled Self ->
      Atomic.compare_and_set t Unlocked locked_nothing

  let inhibit fn = try fn () with _ -> ()

  let protect t fn =
    try
      let (Pack self) = Effect.perform Self in
      lock_as t (Some self) Backoff.default;
      match fn () with
      | value ->
          unlock_as t (Some self) Backoff.default;
          value
      | exception exn ->
          let bt = Printexc.get_raw_backtrace () in
          (* NOTE(dinosaure): we must inhibit exceptions from [unlock_as]. In
             the cancellation case, [fn] didn't probably re-lock the mutex (and
             that's what's intended). So, [unlock_as] can raise another
             exception [Sys_error "Mutex: unlocked"] but [exn] is more important
             to reraise. *)
          inhibit (fun () -> unlock_as t (Some self) Backoff.default);
          Printexc.raise_with_backtrace exn bt
    with Effect.Unhandled Self -> (
      lock_as t None Backoff.default;
      match fn () with
      | value ->
          unlock_as t None Backoff.default;
          value
      | exception exn ->
          let bt = Printexc.get_raw_backtrace () in
          inhibit (fun () -> unlock_as t None Backoff.default);
          Printexc.raise_with_backtrace exn bt)

  type t = state Atomic.t
end

module Condition = struct
  type queue = { head: Trigger.t list; tail: Trigger.t list }
  type state = Empty | Queue of queue

  let create () = Atomic.make Empty

  let broadcast t =
    if Atomic.get t != Empty then
      begin match Atomic.exchange t Empty with
      | Empty -> ()
      | Queue state ->
          List.iter Trigger.signal state.head;
          List.iter Trigger.signal (List.rev state.tail)
      end

  let[@inline always] update_head seen head =
    if head == [] && seen.tail == [] then Empty else Queue { seen with head }

  let[@inline always] of_head head =
    if head = [] then Empty else Queue { head; tail= [] }

  let[@inline always] of_tail tail =
    if tail = [] then Empty else Queue { head= []; tail }

  let rec signal backoff t =
    match Atomic.get t with
    | Empty -> ()
    | Queue state as seen -> (
        match state.head with
        | trigger :: head ->
            signal_compare_and_set backoff t seen (update_head state head)
              trigger
        | [] -> (
            match List.rev state.tail with
            | trigger :: head ->
                signal_compare_and_set backoff t seen (of_head head) trigger
            | [] -> assert false))

  and signal_compare_and_set backoff t seen after trigger =
    if Atomic.compare_and_set t seen after then Trigger.signal trigger
    else signal (Backoff.once backoff) t

  let signal t = signal Backoff.default t

  let rec cleanup backoff trigger t =
    match Atomic.get t with
    | Empty -> ()
    | Queue state as seen -> (
        if state.head != [] then
          match drop_first_or_not_found trigger state.head with
          | head ->
              cleanup_compare_and_set backoff trigger t seen
                (update_head state head)
          | exception Not_found -> (
              match drop_first_or_not_found trigger state.tail with
              | tail ->
                  cleanup_compare_and_set backoff trigger t seen
                    (Queue { state with tail })
              | exception Not_found -> signal t)
        else
          match drop_first_or_not_found trigger state.tail with
          | tail ->
              cleanup_compare_and_set backoff trigger t seen (of_tail tail)
          | exception Not_found -> signal t)

  and cleanup_compare_and_set backoff trigger t seen after =
    if not (Atomic.compare_and_set t seen after) then
      cleanup (Backoff.once backoff) trigger t

  let rec wait backoff prm trigger t mutex =
    let seen = Atomic.get t in
    let after =
      match seen with
      | Empty -> Queue { head= [ trigger ]; tail= [] }
      | Queue state ->
          if state.head != [] then
            Queue { state with tail= trigger :: state.tail }
          else Queue { head= List.rev_append state.tail [ trigger ]; tail= [] }
    in
    if Atomic.compare_and_set t seen after then begin
      let on_cancellation () = cleanup Backoff.default trigger t in
      let finally ~cancelled:_ = () in
      Mutex.unlock_as mutex (Some prm) Backoff.default;
      protect ~finally ~on_cancellation @@ fun () ->
      let _result = Trigger.await trigger in
      let forbid = Promise.exchange prm ~forbid:true in
      Mutex.lock_as mutex (Some prm) Backoff.default;
      Promise.set prm ~forbid
    end
    else wait (Backoff.once backoff) prm trigger t mutex

  let wait t mutex =
    let trigger = Trigger.create () in
    let (Pack self) = Effect.perform Self in
    wait Backoff.default self trigger t mutex

  type t = state Atomic.t
end

module Lazy = struct
  exception Undefined = Stdlib.Lazy.Undefined

  type 'a state =
    | Fun of (unit -> 'a)
    | Run : { prm: _ t; triggers: Trigger.t list } -> 'a state
    | Val of 'a
    | Exn of { exn: exn; trace: Printexc.raw_backtrace }

  type 'a t = 'a state Atomic.t

  let from_val v = Atomic.make (Val v)
  let from_fun fn = Atomic.make (Fun fn)

  let rec cleanup t trigger backoff =
    match Atomic.get t with
    | Val _ | Exn _ -> ()
    | Fun _ -> failwith "impossible"
    | Run r as seen -> (
        match drop_first_or_not_found trigger r.triggers with
        | triggers ->
            let after = Run { r with triggers } in
            if not (Atomic.compare_and_set t seen after) then
              cleanup t trigger (Backoff.once backoff)
        | exception Not_found -> ())

  let rec force : type a b. a t -> b Promise.t -> Backoff.t -> a =
   fun t prm backoff ->
    match Atomic.get t with
    | Val v -> v
    | Exn r -> Printexc.raise_with_backtrace r.exn r.trace
    | Fun fn as seen ->
        let after = Run { prm; triggers= [] } in
        if Atomic.compare_and_set t seen after then begin
          let result =
            match fn () with
            | v -> Val v
            | exception exn ->
                let trace = Printexc.get_raw_backtrace () in
                Exn { exn; trace }
          in
          match Atomic.exchange t result with
          | Val _ | Exn _ | Fun _ -> failwith "impossible"
          | Run r ->
              List.iter Trigger.signal r.triggers;
              force t prm Backoff.default
        end
        else force t prm (Backoff.once backoff)
    | Run r as seen ->
        if Promise.Uid.equal r.prm.uid prm.uid then raise Undefined
        else
          let trigger = Trigger.create () in
          let triggers = trigger :: r.triggers in
          let after = Run { r with triggers } in
          if Atomic.compare_and_set t seen after then begin
            let on_cancellation () = cleanup t trigger Backoff.default in
            let finally ~cancelled:_ = () in
            protect ~on_cancellation ~finally @@ fun () ->
            ignore (Trigger.await trigger);
            force t prm Backoff.default
          end
          else force t prm (Backoff.once backoff)

  let force t =
    match Atomic.get t with
    | Val v -> v
    | Exn r -> Printexc.raise_with_backtrace r.exn r.trace
    | Fun _ | Run _ ->
        let (Pack self) = Effect.perform Self in
        Promise.raise_if_errored self;
        force t self Backoff.default
end

module Sequence = struct
  include Miou_sequence

  let add direction t value = add direction t value; peek_node direction t
end
