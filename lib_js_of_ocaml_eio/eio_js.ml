(* A group of fibers woken from another group resumes from the callback of
   a JavaScript promise created in its own context (see
   [Eio_js_backend.set_wakeup]). *)
let () =
  Eio_js_backend.set_wakeup (fun resume ->
      let open Js_of_ocaml in
      let p, resolve, _ = Promise.with_resolvers () in
      ignore
        (Promise.then_
           (fun () ->
             resume ();
             Promise.resolve ())
           p
          : unit Promise.t);
      fun () -> resolve ())

let start = Eio_js_backend.start

let sleep d =
  Eio_js_backend.await
    ~setup:(fun ~resolve ~reject:_ ->
      Js_of_ocaml.Dom_html.setTimeout resolve (d *. 1000.))
    ~cancel:Js_of_ocaml.Dom_html.clearTimeout

let yield () = sleep 0.
