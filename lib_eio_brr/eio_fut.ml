let () = Eio_brr_wakeup.install ()

let await ?abort fut =
  Eio_js_backend.await
    ~setup:(fun ~resolve ~reject:_ -> Fut.await fut resolve)
    ~cancel:(fun () -> Option.iter (fun f -> f ()) abort)

let await_exn ?abort fut =
  let setup ~resolve ~reject =
    Fut.await fut (fun res ->
        match res with Ok v -> resolve v | Error e -> reject (Jv.Error e))
  in
  Eio_js_backend.await ~setup ~cancel:(fun () ->
      Option.iter (fun f -> f ()) abort)

let error_of_exn = function
  | Jv.Error err -> err
  | exn -> Jv.Error.v (Jstr.v (Printexc.to_string exn))

let make ~sw f =
  Eio.Switch.check sw;
  let fut, set = Fut.create () in
  Eio.Fiber.fork ~sw (fun () -> set (f ()));
  fut

let make_exn ~sw f =
  let fut, set = Fut.create () in
  (match Eio.Switch.get_error sw with
  | None ->
      Eio.Fiber.fork ~sw (fun () ->
          match f () with
          | v -> set (Ok v)
          | exception exn -> set (Error (error_of_exn exn)))
  | Some exn -> set (Error (error_of_exn exn)));
  fut
