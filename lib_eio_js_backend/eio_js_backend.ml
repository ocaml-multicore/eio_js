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
   queues get empty. It becomes active when the function [start] is
   called or when a fiber is resumed.

   There is no protection against busy yielding within a group of
   fibers (see below). Groups take turns: while other groups are
   waiting, a group gives way after each step of its fibers. We expect
   the programs to perform some computations in response to external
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

  val is_empty : 'a t -> bool
end = struct
  type 'a t = { mutable front : 'a list; mutable back : 'a list }

  let create () = { front = []; back = [] }
  let push q v = q.back <- v :: q.back
  let push_head q v = q.front <- v :: q.front

  let pop q =
    match q.front with
    | v :: tl ->
        q.front <- tl;
        Some v
    | [] -> (
        match List.rev q.back with
        | [] -> None
        | v :: tl ->
            q.front <- tl;
            q.back <- [];
            Some v)

  let is_empty q = q.front = [] && q.back = []
end

type suspend = Suspend

(* Fibers are grouped: each call to [start] makes a group, and the fibers
   it forks belong to it. A group stands for a JavaScript execution
   context, e.g. a request in a Cloudflare Worker, where I/O must be done
   on behalf of the right request.

   A group's fibers are run from its own run queue, in turns. A turn is
   "own" when it runs in the group's context: started by [start], or
   from a JavaScript callback registered by one of its fibers (through
   [await]), or from its doorbell. Other wakeups (through [Eio.Promise],
   cancellation, ...) can come from anywhere, e.g. from a fiber of
   another group, or from JavaScript code of another request: they go
   through the group's doorbell, a function made by the wakeup hook
   ({!set_wakeup}) when the group last became idle during an own turn,
   hence in its context. A group without a doorbell (no hook, or it did
   not get idle during an own turn yet) is run in the waker's turn,
   after the current group.

   Groups take turns. A group run in the same turn as the current one
   (no doorbell) waits in [pending]; a group whose doorbell was rung
   waits for a callback, which can only run once the current JavaScript
   turn is over. While other groups are waiting, the current group gives
   way after each step: it goes back to [pending] in the first case,
   and rings its own doorbell in the second case. In the second case, it
   gives way once per doorbell rung by another group, so that a
   doorbell that never fires (its request is over) does not slow down
   the others. *)

type group = {
  queue : (unit -> suspend) Run_queue.t;
  mutable live : int;  (** Fibers not finished. *)
  mutable doorbell : (unit -> unit) option;
      (** Made during an own turn, not rung yet. *)
  mutable rung : bool;  (** Its doorbell was rung and has not fired yet. *)
  mutable queued : bool;  (** In [pending]. *)
  mutable seen : int;
      (** Doorbells rung when it last gave way through a doorbell of its own. *)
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

let default_uncaught_exception_handler exn raw_backtrace =
  Printexc.default_uncaught_exception_handler exn raw_backtrace;
  exit 2

let uncaught_exception_handler = ref default_uncaught_exception_handler
let set_uncaught_exception_handler fn = uncaught_exception_handler := fn

module Scheduler : sig
  val new_group : unit -> group
  val is_current : group -> bool

  val activate : group -> (unit -> suspend) -> unit
  (** Run a new group. *)

  val next : unit -> suspend

  val wake : group -> (unit -> suspend) -> unit
  (** Queue a fiber woken from anywhere. *)

  val resume : group -> (unit -> suspend) -> unit
  (** Queue a fiber resumed from a JavaScript callback it registered. *)

  val push : group -> (unit -> suspend) -> unit
  (** Queue a fiber of the current group. *)

  val push_head : group -> (unit -> suspend) -> unit
end = struct
  (* The group being run, if any. *)
  let current : group option ref = ref None

  (* Whether the current turn is an own turn of [current]. *)
  let own_turn = ref false

  (* Fibers run since [current] got the turn. *)
  let steps = ref 0

  (* Groups to run in this turn, after the current one, and whether the
     turn is theirs. *)
  let pending : (group * bool) Queue.t = Queue.create ()

  (* Doorbells rung so far, and doorbells rung and not fired yet. *)
  let rings = ref 0
  let outstanding = ref 0

  let new_group () =
    {
      queue = Run_queue.create ();
      live = 0;
      doorbell = None;
      rung = false;
      queued = false;
      seen = -1 (* Gives way to the doorbells already rung. *);
    }

  let is_current g = match !current with Some g' -> g' == g | None -> false

  let queue g ~own =
    if not g.queued then begin
      g.queued <- true;
      Queue.push (g, own) pending
    end

  let set_rung g b =
    if g.rung <> b then begin
      g.rung <- b;
      if b then begin
        incr rings;
        incr outstanding
      end
      else decr outstanding
    end

  let doorbells_waiting g =
    (!outstanding > if g.rung then 1 else 0) && !rings > g.seen

  let others_waiting g = (not (Queue.is_empty pending)) || doorbells_waiting g

  let rec enter g ~own =
    current := Some g;
    own_turn := own;
    steps := 0;
    match next () with
    | Suspend -> ()
    | exception exn ->
        (* Leave the scheduler in a usable state. Prepare doorbells if in
           an own turn, and resume remaining groups via their doorbells
           when available (falling back to [pending]). *)
        let bt = Printexc.get_raw_backtrace () in
        let defer g' ~own =
          let has_work = not (Run_queue.is_empty g'.queue) in
          (if
             (g'.live > 0 || has_work)
             && Option.is_none g'.doorbell && own && not g'.rung
           then try g'.doorbell <- make_doorbell g' with _ -> ());
          if has_work && not g'.rung then
            match g'.doorbell with
            | Some d when not g'.queued -> (
                g'.doorbell <- None;
                try ring g' d ~fallback:(fun () -> queue g' ~own:false)
                with _ -> queue g' ~own:false)
            | _ -> queue g' ~own:false
        in
        let waiting = ref [] in
        while not (Queue.is_empty pending) do
          let g', own = Queue.pop pending in
          g'.queued <- false;
          waiting := (g', own) :: !waiting
        done;
        (match !current with
        | Some g' ->
            current := None;
            defer g' ~own:!own_turn
        | None -> ());
        List.iter (fun (g', own) -> defer g' ~own) (List.rev !waiting);
        Printexc.raise_with_backtrace exn bt

  and next () =
    let g = Option.get !current in
    if !steps > 0 && (not (Run_queue.is_empty g.queue)) && others_waiting g then
      give_way g
    else
      match Run_queue.pop g.queue with
      | Some fn ->
          incr steps;
          fn ()
      | None ->
          (* [g] is idle. Prepare its doorbell if in its context. *)
          if g.live > 0 && Option.is_none g.doorbell && !own_turn && not g.rung
          then g.doorbell <- make_doorbell g;
          switch ()

  and switch () =
    match Queue.take_opt pending with
    | Some (g, own) ->
        g.queued <- false;
        current := Some g;
        own_turn := own;
        steps := 0;
        next ()
    | None ->
        current := None;
        Suspend

  (* Let the waiting groups run, and run [g] again after them. *)
  and give_way g =
    if doorbells_waiting g then begin
      (* Some waiting groups wait for the end of the JavaScript turn:
         resume [g] in a later turn, through its doorbell, so that this
         turn can end even while [pending] is not empty. *)
      if g.rung then
        (* Its doorbell, rung earlier, may fire before those of the
           waiting groups: [g] will give way again then. *)
        switch ()
      else begin
        let doorbell =
          match g.doorbell with
          | Some _ as d -> d
          | None -> if !own_turn then make_doorbell g else None
        in
        g.doorbell <- None;
        Option.iter (fun d -> ring g d ~fallback:ignore) doorbell;
        g.seen <- !rings;
        (* If [g]'s doorbell could not be rung (or was answered right
           away), give way within [pending] if needed, or keep running. *)
        if g.rung then switch ()
        else if not (Queue.is_empty pending) then begin
          queue g ~own:!own_turn;
          switch ()
        end
        else next ()
      end
    end
    else begin
      queue g ~own:!own_turn;
      switch ()
    end

  and make_doorbell g =
    match !wakeup with
    | None -> None
    | Some make -> (
        match make (answer g) with
        | d -> Some d
        | exception exn ->
            let bt = Printexc.get_raw_backtrace () in
            !uncaught_exception_handler exn bt;
            None)

  and ring g d ~fallback =
    set_rung g true;
    match d () with
    | () -> ()
    | exception exn ->
        let bt = Printexc.get_raw_backtrace () in
        set_rung g false;
        fallback ();
        !uncaught_exception_handler exn bt

  (* Called by the doorbell, in [g]'s context. *)
  and answer g () =
    if g.rung then begin
      set_rung g false;
      match !current with
      | None -> enter g ~own:true
      | Some g' when g' == g -> ()
      | Some _ -> schedule g
    end

  (* Run [g] later, in its own context if possible. *)
  and schedule g =
    if not (g.queued || g.rung) then
      match g.doorbell with
      | Some d ->
          g.doorbell <- None;
          ring g d ~fallback:(fun () -> run_here g)
      | None -> run_here g

  (* Run [g] in the current context. *)
  and run_here g =
    match !current with
    | None -> enter g ~own:false
    | Some _ -> queue g ~own:false

  let activate g fn =
    Run_queue.push g.queue fn;
    match !current with
    | None -> enter g ~own:true
    | Some _ -> queue g ~own:!own_turn

  let push g fn =
    assert (is_current g);
    Run_queue.push g.queue fn

  let wake g fn =
    Run_queue.push g.queue fn;
    match !current with
    | Some g' when g' == g -> ()
    | Some _ -> schedule g
    | None ->
        if (Option.is_some g.doorbell || g.rung) && not g.queued then schedule g
        else enter g ~own:false

  let resume g fn =
    Run_queue.push g.queue fn;
    match !current with
    | Some g' when g' == g -> ()
    | Some _ -> schedule g
    | None -> enter g ~own:true

  let push_head g fn =
    assert (is_current g);
    Run_queue.push_head g.queue fn
end

type _ Effect.t += Enter : ('a Suspended.t -> unit) -> 'a Effect.t

let enter fn = Effect.perform (Enter fn)

let start main =
  let group = Scheduler.new_group () in
  let rec fork ~new_fiber:fiber fn =
    group.live <- group.live + 1;
    Trace.fiber (Fiber_context.tid fiber);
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
          (fun (type a)
            (e : a Effect.t)
            :
            ((a, suspend) Effect.Deep.continuation -> suspend) option
          ->
            match e with
            | Eio.Private.Effects.Suspend f ->
                Some
                  (fun k ->
                    let k = { Suspended.k; fiber; group } in
                    f fiber (function
                      | Ok v ->
                          Scheduler.wake group (fun () ->
                              Suspended.continue k v)
                      | Error ex ->
                          Scheduler.wake group (fun () ->
                              Suspended.discontinue k ex));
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
                    Scheduler.push_head group (fun () ->
                        Suspended.continue k ());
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
  let state = ref (`Pending k) in
  let finish () =
    match !state with
    | `Pending k ->
        state := `Done;
        Fiber_context.clear_cancel_fn k.fiber;
        Some k
    | `Cancelling _ | `Done -> None
  in
  (* [resolve] and [reject] are called from JavaScript callbacks set up
     by [setup], in the fiber's context. *)
  let resolve v =
    match finish () with
    | Some k -> Scheduler.resume k.group (fun () -> Suspended.continue k v)
    | None -> ()
  in
  let reject exn =
    match finish () with
    | Some k -> Scheduler.resume k.group (fun () -> Suspended.discontinue k exn)
    | None -> ()
  in
  Fiber_context.set_cancel_fn k.fiber (fun exn ->
      match !state with
      | `Pending k ->
          state := `Cancelling (k, exn);
          Fiber_context.clear_cancel_fn k.fiber
      | `Cancelling _ | `Done -> ());
  match setup ~resolve ~reject with
  | exception exn -> (
      match !state with
      | `Cancelling (k, cancel_exn) ->
          state := `Done;
          Scheduler.push k.group (fun () -> Suspended.discontinue k cancel_exn)
      | `Pending _ | `Done -> reject exn)
  | id -> (
      match !state with
      | `Done -> ()
      | `Cancelling (k, exn) ->
          state := `Done;
          Scheduler.push k.group (fun () ->
              match cancel id with
              | () -> Suspended.discontinue k exn
              | exception exn' -> Suspended.discontinue k exn')
      | `Pending k ->
          Fiber_context.set_cancel_fn k.fiber (fun exn ->
              match finish () with
              | Some k ->
                  if Scheduler.is_current k.group then begin
                    (* Cancelled from the fiber's group: cancel right away. An
                       exception raised by [cancel] goes to the canceller. *)
                    Scheduler.push k.group (fun () ->
                        Suspended.discontinue k exn);
                    cancel id
                  end
                  else
                    (* Cancelled from elsewhere: cancel in the fiber's context,
                       when it is resumed. An exception raised by [cancel] is
                       raised in the fiber, instead of the cancellation. *)
                    Scheduler.wake k.group (fun () ->
                        match cancel id with
                        | () -> Suspended.discontinue k exn
                        | exception exn' -> Suspended.discontinue k exn')
              | None -> ()))
