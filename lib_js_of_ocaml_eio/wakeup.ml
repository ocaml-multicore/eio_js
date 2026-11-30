(* A group of fibers woken from elsewhere resumes from the callback of a
   JavaScript promise created in its own context (see
   [Eio_js_backend.set_wakeup]). Every module that suspends fibers calls
   [install], so that the hook is set whichever modules are linked. *)

open Js_of_ocaml

let make resume =
  let ring = ref ignore in
  let p = Promise.make (fun ~resolve ~reject:_ -> ring := resolve) in
  ignore
    (Promise.then_
       (fun () ->
         resume ();
         Promise.resolve ())
       p
      : unit Promise.t);
  fun () -> !ring ()

let install () = Eio_js_backend.set_wakeup make
