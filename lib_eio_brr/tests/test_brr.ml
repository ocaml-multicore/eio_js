open Eio.Std
open Brr

let print fmt = Printf.printf (fmt ^^ "\n%!")

let test name f =
  print "* %s" name;
  match f () with
  | () -> ()
  | exception ex -> print "unexpected exception: %s" (Printexc.to_string ex)

let await_or_error f =
  match Eio_fut.await_exn f with
  | v -> print "ok: %s" v
  | exception Jv.Error e ->
      print "error: %s" (Jstr.to_string (Jv.Error.message e))

let new_event_target () =
  let ctor = Jv.get Jv.global "EventTarget" in
  let target = Jv.new' ctor [||] in
  let removed = ref 0 in
  let orig_remove = Jv.get target "removeEventListener" in
  Jv.set target "removeEventListener"
    (Jv.callback ~arity:3 (fun typ cb opts ->
         incr removed;
         Jv.apply (Jv.call orig_remove "bind" [| target |]) [| typ; cb; opts |]));
  (Ev.target_of_jv target, removed)

let dispatch_event target name =
  let ctor = Jv.get Jv.global "Event" in
  let ev = Jv.new' ctor [| Jv.of_jstr (Jstr.v name) |] in
  ignore (Jv.call (Ev.target_to_jv target) "dispatchEvent" [| ev |])

let main () =
  test "Eio_fut.await resolved" (fun () ->
      print "got: %s" (Eio_fut.await (Fut.return "a")));
  test "Eio_fut.await_exn error" (fun () ->
      await_or_error (Fut.error (Jv.Error.v (Jstr.v "boom"))));
  test "Eio_fut.await abort on cancel" (fun () ->
      let fut, set = Fut.create () in
      let r =
        Fiber.first
          (fun () -> Eio_fut.await ~abort:(fun () -> print "aborted") fut)
          (fun () ->
            Eio_brr.G.set_timeout ~ms:10;
            "timeout")
      in
      print "first: %s" r;
      set "late";
      Eio_brr.G.set_timeout ~ms:10);
  test "Eio_fut.await_exn abort on cancel" (fun () ->
      let fut, set = Fut.create () in
      let r =
        Fiber.first
          (fun () -> Eio_fut.await_exn ~abort:(fun () -> print "aborted") fut)
          (fun () ->
            Eio_brr.G.set_timeout ~ms:10;
            "timeout")
      in
      print "first: %s" r;
      set (Ok "late");
      Eio_brr.G.set_timeout ~ms:10);
  test "Eio_fut.make resolves" (fun () ->
      Switch.run @@ fun sw ->
      let fut =
        Eio_fut.make ~sw (fun () ->
            Eio_brr.G.set_timeout ~ms:10;
            "b")
      in
      print "got: %s" (Eio_fut.await fut));
  test "Eio_fut.make on finished switch raises" (fun () ->
      let sw = Switch.run Fun.id in
      match Eio_fut.make ~sw (fun () -> "never") with
      | _ -> print "unexpected ok"
      | exception Invalid_argument msg ->
          print "raised Invalid_argument: %s" msg);
  test "Eio_fut.make fails the switch and never determines the future"
    (fun () ->
      let determined = ref false in
      (match
         Switch.run @@ fun sw ->
         let fut = Eio_fut.make ~sw (fun () -> failwith "make fail") in
         Fut.await fut (fun _ -> determined := true)
       with
      | () -> print "unexpected ok"
      | exception Failure msg -> print "switch failed with: %s" msg);
      Eio_brr.G.set_timeout ~ms:10;
      print "determined: %b" !determined);
  test "Eio_fut.make_exn resolves" (fun () ->
      Switch.run @@ fun sw ->
      let fut =
        Eio_fut.make_exn ~sw (fun () ->
            Eio_brr.G.set_timeout ~ms:10;
            "c")
      in
      await_or_error fut);
  test "Eio_fut.make_exn catches Jv.Error" (fun () ->
      Switch.run @@ fun sw ->
      let fut =
        Eio_fut.make_exn ~sw (fun () ->
            raise (Jv.Error (Jv.Error.v (Jstr.v "js fail"))))
      in
      await_or_error fut;
      print "switch not failed");
  test "Eio_fut.make_exn catches OCaml exn" (fun () ->
      Switch.run @@ fun sw ->
      let fut = Eio_fut.make_exn ~sw (fun () -> failwith "ocaml fail") in
      await_or_error fut;
      print "switch not failed");
  test "Eio_fut.make_exn on cancelled switch" (fun () ->
      let fut = ref None in
      (try
         Switch.run @@ fun sw ->
         Switch.fail sw Exit;
         fut :=
           Some
             (Eio_fut.make_exn ~sw (fun () ->
                  print "should not run";
                  "d"))
       with Exit -> print "switch failed with Exit");
      await_or_error (Option.get !fut));
  test "Eio_fut.make_exn cancelled while running" (fun () ->
      let fut = ref None in
      (try
         Switch.run @@ fun sw ->
         fut :=
           Some
             (Eio_fut.make_exn ~sw (fun () ->
                  Eio_brr.G.set_timeout ~ms:10000;
                  "e"));
         Eio_brr.G.set_timeout ~ms:10;
         Switch.fail sw Exit
       with Exit -> print "switch failed with Exit");
      await_or_error (Option.get !fut));
  test "Eio_brr.Ev.next receives event" (fun () ->
      let target, _ = new_event_target () in
      let typ = Ev.Type.create (Jstr.v "hello") in
      Fiber.both
        (fun () ->
          let ev = Eio_brr.Ev.next typ target in
          print "event: %s" (Jstr.to_string (Ev.Type.name (Ev.type' ev))))
        (fun () ->
          Eio_brr.G.set_timeout ~ms:10;
          dispatch_event target "hello"));
  test "Eio_brr.Ev.next unlisten on cancel" (fun () ->
      let target, removed = new_event_target () in
      let typ = Ev.Type.create (Jstr.v "never") in
      let r =
        Fiber.first
          (fun () ->
            ignore (Eio_brr.Ev.next typ target);
            "event")
          (fun () ->
            Eio_brr.G.set_timeout ~ms:10;
            "cancelled")
      in
      print "first: %s (removed: %d)" r !removed);
  test "cross-group wakeup" (fun () ->
      let shared, set_shared = Eio.Promise.create () in
      let done_a, set_done_a = Eio.Promise.create () in
      let done_b, set_done_b = Eio.Promise.create () in
      Eio_brr.start (fun () ->
          let v = Eio.Promise.await shared in
          print "A woke: %s" v;
          Eio.Promise.resolve set_done_a ());
      Eio_brr.start (fun () ->
          Eio_brr.G.set_timeout ~ms:10;
          Eio.Promise.resolve set_shared "from B";
          print "B resolved";
          Fiber.yield ();
          print "B after yield";
          Eio.Promise.resolve set_done_b ());
      Eio.Promise.await done_a;
      Eio.Promise.await done_b);
  test "uncaught exception without exit" (fun () ->
      (* As in a browser: no [process.exit] (nor [quit]). The exception
         is reported on stderr, and the other fibers keep running. *)
      let process = Jv.get Jv.global "process" in
      Jv.set Jv.global "process" Jv.undefined;
      (* Called from a fiber, [start] only queues the new group: the
         exception is raised once the current fiber is suspended. *)
      Eio_brr.start (fun () -> failwith "boom");
      print "start returned";
      Eio_brr.G.set_timeout ~ms:10;
      Jv.set Jv.global "process" process;
      print "still running")

let () = Eio_brr.start main
