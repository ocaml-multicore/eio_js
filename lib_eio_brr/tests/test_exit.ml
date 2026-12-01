(* With the default handler, an uncaught exception exits the program
   (with status 2) when this is possible, as under node. *)

let () =
  Eio_brr.start (fun () ->
      Eio_brr.G.set_timeout ~ms:1;
      failwith "boom");
  Eio_brr.start (fun () ->
      Eio_brr.G.set_timeout ~ms:100;
      prerr_endline "should have exited")
