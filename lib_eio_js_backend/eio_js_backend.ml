(*
 * Copyright (C) 2021-2023 Thomas Leonard
 * Copyright (C) 2023 Patrick Ferris
 * Copyright (C) 2024 Jérôme Vouillon
 *
 * Permission to use, copy, modify, and distribute this software for any
 * purpose with or without fee is hereby granted, provided that the above
 * copyright notice and this permission notice appear in all copies.
 *
 * THE SOFTWARE IS PROVIDED "AS IS" AND THE AUTHOR DISCLAIMS ALL WARRANTIES
 * WITH REGARD TO THIS SOFTWARE INCLUDING ALL IMPLIED WARRANTIES OF
 * MERCHANTABILITY AND FITNESS. IN NO EVENT SHALL THE AUTHOR BE LIABLE FOR
 * ANY SPECIAL, DIRECT, INDIRECT, OR CONSEQUENTIAL DAMAGES OR ANY DAMAGES
 * WHATSOEVER RESULTING FROM LOSS OF USE, DATA OR PROFITS, WHETHER IN AN
 * ACTION OF CONTRACT, NEGLIGENCE OR OTHER TORTIOUS ACTION, ARISING OUT OF
 * OR IN CONNECTION WITH THE USE OR PERFORMANCE OF THIS SOFTWARE.
 *)

(* The scheduler executes eagerly the active fibers until the run
   queue gets empty. It becomes active when the function [start] is
   called or when a fiber is resumed.

   There is no protection against busy yielding. We expect the
   programs to perform some computations in response to external
   events for some finite amount of time and to be otherwise idle.
*)

module Fiber_context = Eio.Private.Fiber_context
module Trace = Eio.Private.Trace

module Run_queue : sig
  type 'a t
  (* A queue that supports pushing to the head of the queue *)

  val create : unit -> 'a t

  val push : 'a t -> 'a -> unit
  (** [push q v] pushes a new item [v] to the back of the queue [q] *)

  val push_head : 'a t -> 'a -> unit
  (** [push_head q v] pushes a new item [v] to the head of the queue [q] *)

  val pop : 'a t -> 'a option
  (** [pop q] pops the next item of the queue if available. *)
end = struct
  type 'a t = 'a Lwt_dllist.t

  let create () = Lwt_dllist.create ()
  let push q v = ignore (Lwt_dllist.add_r v q : 'a Lwt_dllist.node)
  let push_head q v = ignore (Lwt_dllist.add_l v q : 'a Lwt_dllist.node)
  let pop q = Lwt_dllist.take_opt_l q
end

type suspend = Suspend

(* Fibers are grouped: each call to [start] makes a group, and the fibers
   it forks belong to it. A group stands for a JavaScript execution
   context, e.g. a request in a Cloudflare Worker, where I/O must be done
   on behalf of the right request.

   A group's fibers are run from its own run queue. A fiber resumed from a
   JavaScript callback runs right away: the callback was registered by the
   fiber itself, so it runs in the right context. A fiber woken by a fiber
   of another group (e.g. through an [Eio.Promise]) is queued, and its
   group is resumed later through its "doorbell": a function made by the
   wakeup hook ({!set_wakeup}) when the group last became idle, hence in
   its own context. Without a hook, the group is run in the same turn,
   after the current one. *)

type group = {
  queue : (unit -> suspend) Run_queue.t;
  mutable live : int;  (** Fibers not finished. *)
  mutable doorbell : (unit -> unit) option;
  mutable pending : bool;  (** In [pending], or its doorbell was rung. *)
}

module Suspended = struct
  type 'a t = {
    fiber : Eio.Private.Fiber_context.t;
    group : group;
    k : ('a, suspend) Effect.Deep.continuation;
  }

  let tid t = Eio.Private.Fiber_context.tid t.fiber

  let continue t v =
    Trace.fiber (tid t);
    Effect.Deep.continue t.k v

  let discontinue t ex =
    Trace.fiber (tid t);
    Effect.Deep.discontinue t.k ex
end

let wakeup : ((unit -> unit) -> unit -> unit) option ref = ref None
let set_wakeup make = wakeup := Some make

module Scheduler : sig
  val new_group : unit -> group
  val activate : group -> (unit -> suspend) -> unit
  val next : unit -> suspend
  val enqueue_thread : 'a Suspended.t -> 'a -> unit
  val enqueue_failed_thread : 'a Suspended.t -> exn -> unit
  val enqueue_at_head : 'a Suspended.t -> 'a -> unit
end = struct
  (* The group being run, if any. *)
  let current : group option ref = ref None

  (* Groups to run in this turn, after the current one. *)
  let pending : group Queue.t = Queue.create ()

  let new_group () = { queue = Run_queue.create (); live = 0; doorbell = None; pending = false }

  let rec next () =
    let g = Option.get !current in
    match Run_queue.pop g.queue with
    | Some fn -> fn ()
    | None -> (
        (* [g] is idle. Prepare its doorbell while in its context. *)
        (match (!wakeup, g.doorbell) with
        | Some make, None when g.live > 0 ->
            g.doorbell <-
              Some
                (make (fun () ->
                     g.pending <- false;
                     run g))
        | _ -> ());
        match Queue.take_opt pending with
        | Some g' ->
            g'.pending <- false;
            current := Some g';
            next ()
        | None ->
            current := None;
            Suspend)

  and run g =
    match !current with
    | None ->
        current := Some g;
        let Suspend = next () in
        ()
    | Some g' when g' == g -> ()
    | Some _ -> schedule g

  (* Run [g] later, in its own context if possible. *)
  and schedule g =
    if not g.pending then begin
      g.pending <- true;
      match g.doorbell with
      | Some ring ->
          g.doorbell <- None;
          ring ()
      | None -> Queue.push g pending
    end

  let activate g fn =
    Run_queue.push g.queue fn;
    match !current with None -> run g | Some _ -> if not g.pending then (g.pending <- true; Queue.push g pending)

  let enqueue (k : _ Suspended.t) fn =
    Run_queue.push k.group.queue fn;
    run k.group

  let enqueue_thread k v = enqueue k (fun () -> Suspended.continue k v)
  let enqueue_failed_thread k v = enqueue k (fun () -> Suspended.discontinue k v)

  let enqueue_at_head (k : _ Suspended.t) v =
    assert (match !current with Some g -> g == k.group | None -> false);
    Run_queue.push_head k.group.queue (fun () -> Suspended.continue k v)
end

let default_uncaught_exception_handler exn raw_backtrace =
  Printexc.default_uncaught_exception_handler exn raw_backtrace;
  exit 2

let uncaught_exception_handler = ref default_uncaught_exception_handler
let set_uncaught_exception_handler fn = uncaught_exception_handler := fn

type _ Effect.t += Enter : ('a Suspended.t -> unit) -> 'a Effect.t

let enter fn = Effect.perform (Enter fn)

let start main =
  let group = Scheduler.new_group () in
  let rec fork ~new_fiber:fiber fn =
    group.live <- group.live + 1;
    Effect.Deep.match_with fn ()
      {
        retc =
          (fun () ->
            group.live <- group.live - 1;
            Fiber_context.destroy fiber;
            Scheduler.next ());
        exnc =
          (fun ex ->
            let bt = Printexc.get_raw_backtrace () in
            group.live <- group.live - 1;
            Fiber_context.destroy fiber;
            !uncaught_exception_handler ex bt;
            Scheduler.next ());
        effc =
          (fun (type a) (e : a Effect.t) :
               ((a, suspend) Effect.Deep.continuation -> suspend) option ->
            match e with
            | Eio.Private.Effects.Suspend f ->
                Some
                  (fun k ->
                    let k = { Suspended.k; fiber; group } in
                    f fiber (function
                      | Ok v -> Scheduler.enqueue_thread k v
                      | Error ex -> Scheduler.enqueue_failed_thread k ex);
                    Scheduler.next ())
            | Enter fn ->
                Some
                  (fun k ->
                    match Fiber_context.get_error fiber with
                    | Some exn -> Effect.Deep.discontinue k exn
                    | None ->
                        fn { Suspended.k; fiber; group };
                        Scheduler.next ())
            | Eio.Private.Effects.Fork (new_fiber, f) ->
                Some
                  (fun k ->
                    let k = { Suspended.k; fiber; group } in
                    Scheduler.enqueue_at_head k ();
                    fork ~new_fiber f)
            | Eio.Private.Effects.Get_context ->
                Some (fun k -> Effect.Deep.continue k fiber)
            | _ -> None);
      }
  in
  let new_fiber = Fiber_context.make_root () in
  Scheduler.activate group (fun () -> fork ~new_fiber main)

let await ~setup ~cancel =
  enter @@ fun k ->
  let resumed = ref false in
  let resolve v =
    if not !resumed then (
      resumed := true;
      Fiber_context.clear_cancel_fn k.fiber;
      Scheduler.enqueue_thread k v)
  in
  let reject exn =
    if not !resumed then (
      resumed := true;
      Fiber_context.clear_cancel_fn k.fiber;
      Scheduler.enqueue_failed_thread k exn)
  in
  Fiber_context.set_cancel_fn k.fiber reject;
  try
    let id = setup ~resolve ~reject in
    Fiber_context.set_cancel_fn k.fiber (fun exn ->
        cancel id;
        reject exn)
  with exn -> reject exn
