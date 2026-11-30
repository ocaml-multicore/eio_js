(* A group of fibers woken from elsewhere resumes from the callback of a
   future created in its own context (see [Eio_js_backend.set_wakeup]).
   Every module that suspends fibers calls [install], so that the hook
   is set whichever modules are linked. *)

let make resume =
  let fut, set = Fut.create () in
  Fut.await fut resume;
  fun () -> set ()

let install () = Eio_js_backend.set_wakeup make
