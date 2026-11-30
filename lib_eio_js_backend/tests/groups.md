# Setting up the environment

```ocaml
# #require "eio_js_backend";;
# Eio_js_backend.set_uncaught_exception_handler
    (fun exn _ -> Format.eprintf "@[Exception:@ %s.@]@." (Printexc.to_string exn))
- : unit = ()
```

```ocaml
open Eio.Std
let start = Eio_js_backend.start
```

# Without a wakeup hook

A group woken by another group runs in the same turn, after it:

```ocaml
# let p, r = Promise.create ();;
val p : '_weak1 Promise.t = <abstr>
val r : '_weak1 Promise.u = <abstr>
# start (fun () -> traceln "A waits"; traceln "A got %s" (Promise.await p));;
+A waits
- : unit = ()
# start (fun () -> Promise.resolve r "x"; traceln "B continues");;
+B continues
+A got x
- : unit = ()
```

Groups take turns: a group started by another one runs while the
latter is yielding:

```ocaml
# start (fun () ->
    let flag = ref false in
    start (fun () -> traceln "B runs"; flag := true);
    while not !flag do Fiber.yield () done;
    traceln "A done");;
+B runs
+A done
- : unit = ()
```

The scheduler is still usable when the uncaught exception handler
raises an exception:

```ocaml
# Eio_js_backend.set_uncaught_exception_handler (fun exn _ -> raise exn);;
- : unit = ()
# start (fun () -> failwith "boom");;
Exception: Failure "boom".
# Eio_js_backend.set_uncaught_exception_handler
    (fun exn _ -> Format.eprintf "@[Exception:@ %s.@]@." (Printexc.to_string exn));;
- : unit = ()
# start (fun () -> traceln "still running");;
+still running
- : unit = ()
```

Only the first call to `resolve` or `reject` has an effect, here from
outside the scheduler, as from a JavaScript callback:

```ocaml
# let resolvers : ((string -> unit) * (exn -> unit)) option ref = ref None;;
val resolvers : ((string -> unit) * (exn -> unit)) option ref =
  {contents = None}
# let report f =
    match f () with
    | v -> traceln "got %s" v
    | exception ex -> traceln "raised %s" (Printexc.to_string ex);;
val report : (unit -> string) -> unit = <fun>
# let await_stashed () =
    Eio_js_backend.await
      ~setup:(fun ~resolve ~reject -> resolvers := Some (resolve, reject))
      ~cancel:(fun () -> traceln "cancel");;
val await_stashed : unit -> string = <fun>
# start (fun () -> report await_stashed);;
- : unit = ()
# let resolve, reject = Option.get !resolvers in
  reject (Failure "rejected");
  resolve "late";
  reject Exit;;
+raised Failure("rejected")
- : unit = ()
```

`resolve` and `reject` are ignored once the fiber is cancelled:

```ocaml
# start (fun () ->
    Fiber.first
      (fun () -> report await_stashed)
      (fun () -> traceln "cancelling"));;
+cancelling
+cancel
+raised Cancelled: Eio__core__Fiber.Not_first
- : unit = ()
# let resolve, reject = Option.get !resolvers in
  resolve "late";
  reject Exit;;
- : unit = ()
```

If `setup` raises, the fiber gets the exception, unless it was already
resumed:

```ocaml
# start (fun () ->
    report (fun () ->
        Eio_js_backend.await
          ~setup:(fun ~resolve:_ ~reject:_ -> failwith "setup failed")
          ~cancel:(fun () -> traceln "should not cancel")));;
+raised Failure("setup failed")
- : unit = ()
# start (fun () ->
    report (fun () ->
        Eio_js_backend.await
          ~setup:(fun ~resolve ~reject:_ ->
            resolve "sync";
            failwith "ignored")
          ~cancel:(fun () -> traceln "should not cancel")));;
+got sync
- : unit = ()
```

# With a wakeup hook

The doorbells are rung into a queue, which stands for the JavaScript
event loop:

```ocaml
let doorbells = Queue.create ()

let event_loop () =
  while not (Queue.is_empty doorbells) do (Queue.pop doorbells) () done

let () =
  Eio_js_backend.set_wakeup (fun resume ->
      fun () -> traceln "(ring)"; Queue.push resume doorbells)
```

A group woken by another group runs later, from its doorbell:

```ocaml
# let p, r = Promise.create ();;
val p : '_weak2 Promise.t = <abstr>
val r : '_weak2 Promise.u = <abstr>
# start (fun () -> traceln "A waits"; traceln "A got %s" (Promise.await p));;
+A waits
- : unit = ()
# start (fun () -> Promise.resolve r "x"; traceln "B continues");;
+(ring)
+B continues
- : unit = ()
# event_loop ();;
+A got x
- : unit = ()
```

So does a group woken from outside any fiber:

```ocaml
# let p, r = Promise.create ();;
val p : '_weak3 Promise.t = <abstr>
val r : '_weak3 Promise.u = <abstr>
# start (fun () -> traceln "A waits"; traceln "A got %s" (Promise.await p));;
+A waits
- : unit = ()
# Promise.resolve r "y"; traceln "resolved";;
+(ring)
+resolved
- : unit = ()
# event_loop ();;
+A got y
- : unit = ()
```

A fiber resumed from a callback it registered runs right away:

```ocaml
# let callback = ref ignore;;
val callback : ('_weak4 -> unit) ref = {contents = <fun>}
# start (fun () ->
    traceln "A got %s"
      (Eio_js_backend.await
         ~setup:(fun ~resolve ~reject:_ -> callback := resolve)
         ~cancel:ignore));;
- : unit = ()
# !callback "z";;
+A got z
- : unit = ()
```

Groups take turns: a group yielding gives way to a group whose doorbell
was rung, through its own doorbell:

```ocaml
# let p, r = Promise.create ();;
val p : '_weak5 Promise.t = <abstr>
val r : '_weak5 Promise.u = <abstr>
# let flag = ref false;;
val flag : bool ref = {contents = false}
# start (fun () -> Promise.await p; traceln "B runs"; flag := true);;
- : unit = ()
# start (fun () ->
    Promise.resolve r ();
    while not !flag do Fiber.yield () done;
    traceln "A done");;
+(ring)
+(ring)
- : unit = ()
# event_loop ();;
+B runs
+A done
- : unit = ()
```

A new group gives way to the groups whose doorbell was rung before it
was started:

```ocaml
# let p, r = Promise.create ();;
val p : '_weak6 Promise.t = <abstr>
val r : '_weak6 Promise.u = <abstr>
# let flag = ref false;;
val flag : bool ref = {contents = false}
# start (fun () -> Promise.await p; traceln "B runs"; flag := true);;
- : unit = ()
# Promise.resolve r ();;
+(ring)
- : unit = ()
# start (fun () ->
    while not !flag do Fiber.yield () done;
    traceln "A done");;
+(ring)
- : unit = ()
# event_loop ();;
+B runs
+A done
- : unit = ()
```

Two groups yielding in the same turn also give way to a group waiting
on its doorbell instead of bouncing between each other in [pending]:

```ocaml
# let p, r = Promise.create ();;
val p : '_weak7 Promise.t = <abstr>
val r : '_weak7 Promise.u = <abstr>
# let flag = ref false;;
val flag : bool ref = {contents = false}
# start (fun () -> Promise.await p; traceln "B runs"; flag := true);;
- : unit = ()
# start (fun () ->
    Promise.resolve r ();
    start (fun () ->
        while not !flag do Fiber.yield () done;
        traceln "C done");
    while not !flag do Fiber.yield () done;
    traceln "A done");;
+(ring)
+(ring)
+(ring)
- : unit = ()
# event_loop ();;
+B runs
+A done
+C done
- : unit = ()
```

A group run from a callback while its doorbell was rung gives way
again when its doorbell fires:

```ocaml
# let pa, ra = Promise.create ();;
val pa : '_weak8 Promise.t = <abstr>
val ra : '_weak8 Promise.u = <abstr>
# let pb, rb = Promise.create ();;
val pb : '_weak9 Promise.t = <abstr>
val rb : '_weak9 Promise.u = <abstr>
# let flag = ref false;;
val flag : bool ref = {contents = false}
# let callback = ref ignore;;
val callback : ('_weak10 -> unit) ref = {contents = <fun>}
# start (fun () -> Promise.await pb; traceln "B runs"; flag := true);;
- : unit = ()
# start (fun () ->
    Fiber.both
      (fun () -> Promise.await pa; traceln "A woken")
      (fun () ->
        Eio_js_backend.await
          ~setup:(fun ~resolve ~reject:_ -> callback := resolve)
          ~cancel:ignore;
        Promise.resolve rb ();
        while not !flag do Fiber.yield () done;
        traceln "A done"));;
- : unit = ()
# Promise.resolve ra ();;
+(ring)
- : unit = ()
# !callback ();;
+A woken
+(ring)
- : unit = ()
# event_loop ();;
+(ring)
+B runs
+A done
- : unit = ()
```

A fiber cancelled from another group runs its cancel function in its
own context, when its group is resumed:

```ocaml
# let switch = ref None;;
val switch : '_weak11 option ref = {contents = None}
# let await_forever ~cancel =
    Eio_js_backend.await ~setup:(fun ~resolve:_ ~reject:_ -> ()) ~cancel;;
val await_forever : cancel:(unit -> unit) -> 'a = <fun>
# start (fun () ->
    try
      Switch.run @@ fun sw ->
      switch := Some sw;
      await_forever ~cancel:(fun () -> traceln "A: cancel")
    with ex -> traceln "A: %s" (Printexc.to_string ex));;
- : unit = ()
# start (fun () ->
    Switch.fail (Option.get !switch) (Failure "stop");
    traceln "B continues");;
+(ring)
+B continues
- : unit = ()
# event_loop ();;
+A: cancel
+A: Failure("stop")
- : unit = ()
```

An exception raised by the cancel function is then raised in the
fiber (the switch combines it with the cause of the cancellation):

```ocaml
# start (fun () ->
    try
      Switch.run @@ fun sw ->
      switch := Some sw;
      await_forever ~cancel:(fun () -> failwith "cannot cancel")
    with ex -> traceln "A: %s" (Printexc.to_string ex));;
- : unit = ()
# start (fun () -> Switch.fail (Option.get !switch) (Failure "stop"));;
+(ring)
- : unit = ()
# event_loop ();;
+A: Multiple exceptions:
+- Failure("stop")
+- Failure("cannot cancel")
- : unit = ()
```

Cancelled from its own group, the cancel function is called right
away:

```ocaml
# start (fun () ->
    Fiber.first
      (fun () -> await_forever ~cancel:(fun () -> traceln "cancel"))
      (fun () -> traceln "done"));;
+done
+cancel
- : unit = ()
```

If the hook fails, the exception is reported and groups are run in the
waker's turn:

```ocaml
# Eio_js_backend.set_wakeup (fun _ -> failwith "no hook");;
- : unit = ()
# let p, r = Promise.create ();;
val p : '_weak12 Promise.t = <abstr>
val r : '_weak12 Promise.u = <abstr>
# start (fun () -> traceln "A got %s" (Promise.await p));;
Exception: Failure("no hook").
- : unit = ()
# start (fun () -> Promise.resolve r "w"; traceln "B continues");;
+B continues
+A got w
- : unit = ()
```

`await` handles synchronous resolution in `setup` without leaving a
stale cancel function, and runs `cancel` if cancelled synchronously
during `setup`:

```ocaml
# start (fun () ->
    Switch.run @@ fun sw ->
    let v =
      Eio_js_backend.await
        ~setup:(fun ~resolve ~reject:_ -> resolve "sync"; ())
        ~cancel:(fun () -> traceln "should not cancel")
    in
    traceln "got %s" v;
    Switch.fail sw Exit);;
+got sync
Exception: Stdlib.Exit.
- : unit = ()
# start (fun () ->
    try
      Switch.run @@ fun sw ->
      Eio_js_backend.await
        ~setup:(fun ~resolve:_ ~reject:_ ->
          Switch.fail sw (Failure "during setup");
          "handle")
        ~cancel:(fun h -> traceln "cancelled %s" h)
    with ex -> traceln "caught: %s" (Printexc.to_string ex));;
+cancelled handle
+caught: Failure("during setup")
- : unit = ()
```

If ringing a doorbell raises an exception, the exception is reported
and the woken group falls back to running in the waker's turn:

```ocaml
# Eio_js_backend.set_wakeup (fun _ -> fun () -> failwith "ring failed");;
- : unit = ()
# let p, r = Promise.create ();;
val p : '_weak13 Promise.t = <abstr>
val r : '_weak13 Promise.u = <abstr>
# start (fun () -> traceln "A got %s" (Promise.await p));;
- : unit = ()
# start (fun () -> Promise.resolve r "fallback"; traceln "B continues");;
Exception: Failure("ring failed").
+B continues
+A got fallback
- : unit = ()
```

When the uncaught exception handler raises with a wakeup hook installed,
remaining groups are resumed via their doorbells instead of being
stranded in [pending]:

```ocaml
# Eio_js_backend.set_wakeup (fun resume ->
      fun () -> traceln "(ring)"; Queue.push resume doorbells);;
- : unit = ()
# Eio_js_backend.set_uncaught_exception_handler (fun exn _ -> raise exn);;
- : unit = ()
# let b () = traceln "B still runs";;
val b : unit -> unit = <fun>
# start (fun () ->
    start b;
    failwith "boom");;
+(ring)
Exception: Failure "boom".
# Eio_js_backend.set_uncaught_exception_handler
    (fun exn _ -> Format.eprintf "@[Exception:@ %s.@]@." (Printexc.to_string exn));;
- : unit = ()
# event_loop ();;
+B still runs
- : unit = ()
```
