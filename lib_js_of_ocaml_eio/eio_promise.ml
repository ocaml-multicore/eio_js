open Js_of_ocaml

exception Rejected of Promise.error

(* [Promise.with_resolvers] needs [Promise.withResolvers] (ES2024). *)
let with_resolvers () =
  let resolvers = ref None in
  let p =
    Promise.make (fun ~resolve ~reject -> resolvers := Some (resolve, reject))
  in
  let resolve, reject = Option.get !resolvers in
  (p, resolve, reject)

let await ?abort p =
  Eio_js_backend.await
    ~setup:(fun ~resolve ~reject ->
      ignore
        (Promise.then_
           ~on_error:(fun e ->
             reject (Rejected e);
             Promise.resolve ())
           (fun v ->
             resolve v;
             Promise.resolve ())
           p
          : unit Promise.t))
    ~cancel:(fun () -> Option.iter (fun f -> f ()) abort)

let error_of_exn exn =
  match exn with
  | Rejected e -> e
  | Js.Js_error.Exn e ->
      Promise.error_of_any (Js.Unsafe.inject (Js.Js_error.to_error e))
  | _ -> Promise.error_of_exn exn

let make ~sw f =
  let p, resolve, reject = with_resolvers () in
  (match Eio.Switch.check sw with
  | () ->
      Eio.Fiber.fork ~sw (fun () ->
          match f () with
          | v -> resolve v
          | exception exn -> reject (error_of_exn exn))
  | exception ((Eio.Cancel.Cancelled _ | Invalid_argument _) as exn) ->
      (* The switch is cancelled or finished. *)
      reject (error_of_exn exn));
  p

let run f =
  let p, resolve, reject = with_resolvers () in
  Eio_js_backend.start (fun () ->
      match f () with v -> resolve v | exception exn -> reject (error_of_exn exn));
  p
