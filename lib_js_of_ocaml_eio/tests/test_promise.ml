open Eio.Std
open Js_of_ocaml
open Js_of_ocaml_eio

let print fmt = Printf.printf (fmt ^^ "\n%!")

let with_resolvers () =
  let resolvers = ref None in
  let p =
    Promise.make (fun ~resolve ~reject -> resolvers := Some (resolve, reject))
  in
  let resolve, reject = Option.get !resolvers in
  (p, resolve, reject)

let describe_error e =
  let v = Promise.error_to_any e in
  if Js.instanceof v Js.error_constr then
    Printf.sprintf "JS Error: %s" (Js.to_string (Js.Unsafe.get v "message"))
  else Printf.sprintf "not a JS Error: %s" (Printexc.to_string (Obj.magic v))

let js_error msg =
  Promise.error_of_any
    (Js.Unsafe.inject (new%js Js.error_constr (Js.string msg)))

let test name f =
  print "* %s" name;
  match f () with
  | () -> ()
  | exception ex -> print "unexpected exception: %s" (Printexc.to_string ex)

let await_result p =
  match Eio_promise.await p with
  | v -> print "resolved: %s" v
  | exception Eio_promise.Rejected e -> print "rejected: %s" (describe_error e)

(* An event target that counts calls to [removeEventListener]. *)
let new_event_target () =
  let event_target_constr : (unit -> Dom_html.eventTarget Js.t) Js.constr =
    Js.Unsafe.global##._EventTarget
  in
  let target = new%js event_target_constr () in
  let counter =
    Js.Unsafe.fun_call
      (Js.Unsafe.js_expr
         {|(function (t) {
             var n = { count: 0 };
             var remove = t.removeEventListener;
             t.removeEventListener = function () {
               n.count++;
               return remove.apply(t, arguments);
             };
             return n;
           })|})
      [| Js.Unsafe.inject target |]
  in
  let removed () =
    int_of_float (Js.to_float (Js.Unsafe.get counter "count" : Js.number_t))
  in
  (target, removed)

let dispatch target name =
  let event_constr : (Js.js_string Js.t -> Dom_html.event Js.t) Js.constr =
    Js.Unsafe.global##._Event
  in
  ignore
    (Js.Unsafe.meth_call target "dispatchEvent"
       [| Js.Unsafe.inject (new%js event_constr (Js.string name)) |]
      : bool Js.t)

let main () =
  test "await resolved" (fun () -> await_result (Promise.resolve "a"));
  test "await rejected" (fun () ->
      await_result (Promise.reject (js_error "boom")));
  test "await resolved later" (fun () ->
      let p, resolve, _ = with_resolvers () in
      Fiber.both
        (fun () -> await_result p)
        (fun () ->
          Eio_js.sleep 0.01;
          print "resolving";
          resolve "b"));
  test "await nested promise" (fun () ->
      let p = Promise.resolve (Promise.resolve "c") in
      await_result (Eio_promise.await p));
  test "make resolves" (fun () ->
      Switch.run @@ fun sw ->
      let p =
        Eio_promise.make ~sw (fun () ->
            Eio_js.sleep 0.01;
            "d")
      in
      await_result p);
  test "make rejects (OCaml exception)" (fun () ->
      Switch.run @@ fun sw ->
      let p = Eio_promise.make ~sw (fun () -> failwith "oops") in
      await_result p;
      print "switch not failed");
  test "make rejects (JS exception)" (fun () ->
      Switch.run @@ fun sw ->
      let p =
        Eio_promise.make ~sw (fun () ->
            Js.Js_error.raise_
              (Js.Js_error.of_error
                 (new%js Js.error_constr (Js.string "js oops"))))
      in
      await_result p);
  test "make passes rejections through" (fun () ->
      Switch.run @@ fun sw ->
      let e = js_error "inner" in
      let p =
        Eio_promise.make ~sw (fun () -> Eio_promise.await (Promise.reject e))
      in
      match Eio_promise.await p with
      | _ -> print "resolved"
      | exception Eio_promise.Rejected e' ->
          print "rejected: %s (same object: %b)" (describe_error e')
            (Js.Unsafe.strict_equals (Promise.error_to_any e)
               (Promise.error_to_any e')));
  test "make on cancelled switch" (fun () ->
      let p = ref None in
      (try
         Switch.run @@ fun sw ->
         Switch.fail sw Exit;
         p :=
           Some
             (Eio_promise.make ~sw (fun () ->
                  print "should not run";
                  "e"))
       with Exit -> print "switch failed with Exit");
      await_result (Option.get !p));
  test "make on finished switch" (fun () ->
      let sw = Switch.run Fun.id in
      let p =
        Eio_promise.make ~sw (fun () ->
            print "should not run";
            "e")
      in
      await_result p);
  test "run from inside a fiber" (fun () ->
      let p =
        Eio_promise.run (fun () ->
            Eio_js.sleep 0.01;
            "from run")
      in
      await_result p);
  test "make cancelled while running" (fun () ->
      let p = ref None in
      (try
         Switch.run @@ fun sw ->
         p :=
           Some
             (Eio_promise.make ~sw (fun () ->
                  Eio_js.sleep 10.;
                  "f"));
         Eio_js.sleep 0.01;
         Switch.fail sw Exit
       with Exit -> print "switch failed with Exit");
      await_result (Option.get !p));
  test "cancel await (Fiber.first)" (fun () ->
      let p, resolve, _ = with_resolvers () in
      let r =
        Fiber.first
          (fun () -> Eio_promise.await ~abort:(fun () -> print "aborted") p)
          (fun () ->
            Eio_js.sleep 0.01;
            "timeout")
      in
      print "first: %s" r;
      resolve "late";
      Eio_js.sleep 0.01;
      print "late resolution ignored");
  test "cancel await, late rejection" (fun () ->
      let p, _, reject = with_resolvers () in
      let r =
        Fiber.first
          (fun () -> Eio_promise.await p)
          (fun () ->
            Eio_js.yield ();
            "timeout")
      in
      print "first: %s" r;
      reject (js_error "late");
      Eio_js.sleep 0.01;
      print "late rejection ignored");
  test "Fiber.both with sleeps" (fun () ->
      Fiber.both
        (fun () ->
          Eio_js.sleep 0.02;
          print "slow")
        (fun () ->
          Eio_js.sleep 0.01;
          print "fast"));
  test "Promise.all of made promises" (fun () ->
      Switch.run @@ fun sw ->
      let mk d s =
        Eio_promise.make ~sw (fun () ->
            Eio_js.sleep d;
            s)
      in
      let l = Eio_promise.await (Promise.all [ mk 0.02 "x"; mk 0.01 "y" ]) in
      print "all: %s" (String.concat "," l));
  test "Js_events seq_loop double cancel and cancel_handler" (fun () ->
      let event_target_constr : (unit -> Dom_html.eventTarget Js.t) Js.constr =
        Js.Unsafe.global##._EventTarget
      in
      let event_constr : (Js.js_string Js.t -> Dom_html.event Js.t) Js.constr =
        Js.Unsafe.global##._Event
      in
      let target = new%js event_target_constr () in
      let ev_typ = Dom.Event.make "ping" in
      let dispatch () =
        ignore
          (Js.Unsafe.meth_call target "dispatchEvent"
             [| Js.Unsafe.inject (new%js event_constr (Js.string "ping")) |]
            : bool Js.t)
      in
      Switch.run @@ fun sw ->
      let c =
        Eio_js_events.seq_loop ~sw ~cancel_handler:true
          (Eio_js_events.make_event ev_typ) target (fun _ c ->
            print "ping received";
            c.cancel ();
            c.cancel ();
            Eio_js.sleep 10.;
            print "should not finish")
      in
      dispatch ();
      Eio_js.sleep 0.01;
      c.cancel ();
      print "seq_loop cancelled cleanly");
  test "Js_events.make_event removes its listener" (fun () ->
      let target, removed = new_event_target () in
      let ev_typ = Dom.Event.make "ping" in
      let r =
        Fiber.first
          (fun () ->
            ignore
              (Eio_js_events.make_event ev_typ target : Dom_html.event Js.t);
            "event")
          (fun () ->
            Fiber.yield ();
            dispatch target "ping";
            Eio_js.sleep 0.01;
            "not dispatched")
      in
      print "first: %s (removed: %d)" r (removed ());
      let r =
        Fiber.first
          (fun () ->
            ignore
              (Eio_js_events.make_event ev_typ target : Dom_html.event Js.t);
            "event")
          (fun () ->
            Eio_js.sleep 0.01;
            "cancelled")
      in
      print "first: %s (removed: %d)" r (removed ()));
  test "Js_events.async_loop runs handlers concurrently" (fun () ->
      let target, removed = new_event_target () in
      let ev_typ = Dom.Event.make "ping" in
      Switch.run @@ fun sw ->
      let count = ref 0 in
      let release, set_release = Eio.Promise.create () in
      let c =
        Eio_js_events.async_loop ~sw (Eio_js_events.make_event ev_typ) target
          (fun _ _ ->
            incr count;
            let i = !count in
            print "handler %d starts" i;
            Eio.Promise.await release;
            print "handler %d ends" i)
      in
      dispatch target "ping";
      Eio_js.yield ();
      dispatch target "ping";
      Eio_js.yield ();
      c.cancel ();
      Eio_js.yield ();
      dispatch target "ping";
      print "cancelled (handlers started: %d, removed: %d)" !count (removed ());
      Eio.Promise.resolve set_release ());
  test "uncaught exception without exit" (fun () ->
      (* As in a browser: no [process.exit] (nor [quit]). The exception
         is reported on stderr, and the other fibers keep running. *)
      let process = Js.Unsafe.global##.process in
      Js.Unsafe.global##.process := Js.undefined;
      (* Called from a fiber, [start] only queues the new group: the
         exception is raised once the current fiber is suspended. *)
      Eio_js.start (fun () -> failwith "boom");
      print "start returned";
      Eio_js.sleep 0.01;
      Js.Unsafe.global##.process := process;
      print "still running")

(* Several schedulers started from JavaScript callbacks, as a Worker
   would do for concurrent requests, sharing an Eio promise. *)
let concurrent_starts () =
  print "* concurrent starts";
  let shared, set_shared = Eio.Promise.create () in
  let handle name f =
    let p = Eio_promise.run f in
    print "%s started" name;
    p
  in
  let a =
    handle "A" (fun () ->
        Eio_js.sleep 0.03;
        "A:" ^ Eio.Promise.await shared)
  in
  let b =
    handle "B" (fun () ->
        Eio_js.sleep 0.01;
        Eio.Promise.resolve set_shared "from B";
        "B")
  in
  let c = handle "C" (fun () -> "C:" ^ Eio.Promise.await shared) in
  let d =
    Promise.then_
      ~on_error:(fun e -> Promise.resolve ("D rejected: " ^ describe_error e))
      (fun _ -> Promise.resolve "D resolved?")
      (handle "D" (fun () ->
           Switch.run @@ fun sw ->
           Fiber.fork ~sw (fun () -> Eio_js.sleep 0.02);
           Eio.Promise.await shared |> ignore;
           failwith "D failed"))
  in
  ignore
    (Promise.then_
       (fun l ->
         print "results: %s" (String.concat ", " l);
         print "done";
         Promise.resolve ())
       (Promise.all [ a; b; c; d ])
      : unit Promise.t)

(* A fiber woken by another group (another "request") resumes in its own
   group, after the waker's turn, from a JS promise callback; not in the
   middle of the waker's turn. *)
let cross_group_wakeup () =
  print "* cross-group wakeup";
  let shared, set_shared = Eio.Promise.create () in
  let a =
    Eio_promise.run (fun () ->
        let v = Eio.Promise.await shared in
        print "A woke: %s" v;
        "A")
  in
  let b =
    Eio_promise.run (fun () ->
        Eio_js.sleep 0.01;
        Eio.Promise.resolve set_shared "from B";
        print "B resolved";
        Fiber.yield ();
        print "B after yield";
        "B")
  in
  Promise.then_
    (fun l ->
      print "cross-group results: %s" (String.concat ", " l);
      Promise.resolve ())
    (Promise.all [ a; b ])

let () =
  let p, resolve, _ = with_resolvers () in
  Eio_js.start (fun () ->
      main ();
      resolve ());
  ignore
    (Promise.then_
       (fun () ->
         Promise.then_
           (fun () ->
             concurrent_starts ();
             Promise.resolve ())
           (cross_group_wakeup ()))
       p
      : unit Promise.t)
