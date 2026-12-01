(* A group of fibers woken from elsewhere resumes from the callback of a
   future created in its own context (see [Eio_js_backend.set_wakeup]).
   Every module that suspends fibers calls [install], so that the hook
   is set whichever modules are linked. *)

let make resume =
  let fut, set = Fut.create () in
  Fut.await fut resume;
  fun () -> set ()

(* Whether [exit] can exit the program, following the checks of the
   js_of_ocaml and wasm_of_ocaml runtimes (conservatively, for Wasm).
   Otherwise (in a browser), [exit] raises an exception that cannot be
   caught under Wasm, which leaves the scheduler unusable. *)
let exit_available () =
  let is_function path =
    match Jv.find_path Jv.global path with
    | Some f -> Jstr.equal (Jv.typeof f) (Jstr.v "function")
    | None -> false
  in
  match Sys.backend_type with
  | Other "wasm_of_ocaml" ->
      (* Released Wasm runtimes (up to 6.5) only exit under Node.js; later
         ones also use [quit]. *)
      Option.is_some (Jv.find_path Jv.global [ "process"; "versions"; "node" ])
  | _ ->
      is_function [ "quit" ]
      || is_function [ "process"; "exit" ]
      || is_function [ "std"; "exit" ]

let uncaught_exception_handler exn bt =
  Printexc.default_uncaught_exception_handler exn bt;
  if exit_available () then exit 2

let install () =
  Eio_js_backend.set_wakeup make;
  Eio_js_backend.set_uncaught_exception_handler uncaught_exception_handler
