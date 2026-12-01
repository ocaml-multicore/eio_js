(* With the default handler, an uncaught exception exits the program
   (with status 2) when this is possible, as under node. *)

open Js_of_ocaml_eio

let () =
  Eio_js.start (fun () ->
      Eio_js.sleep 0.001;
      failwith "boom");
  Eio_js.start (fun () ->
      Eio_js.sleep 0.1;
      prerr_endline "should have exited")
