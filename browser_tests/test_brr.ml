(* Tests of eio_brr in a browser (see run.js). *)

open Eio.Std
open Brr
open Brr_io

let print fmt = Printf.printf (fmt ^^ "\n%!")

let test name f =
  print "* %s" name;
  match f () with
  | () -> ()
  | exception ex -> print "unexpected exception: %s" (Printexc.to_string ex)

let fetch_text ?abort ?init url =
  let r = Eio_brr_io.Fetch.url ?abort ?init (Jstr.v url) in
  ( Fetch.Response.status r,
    Jstr.to_string (Eio_brr_io.Fetch.Body.text (Fetch.Response.as_body r)) )

(* Wait for the server to see the client give up on request /slow?id=id *)
let check_aborted id =
  let rec loop n =
    let _, s = fetch_text ("aborted?id=" ^ id) in
    if s = "true" then true
    else if n = 0 then false
    else (
      Eio_brr.G.set_timeout ~ms:50;
      loop (n - 1))
  in
  print "server saw the request aborted: %b" (loop 100)

let main () =
  test "G.request_animation_frame" (fun () ->
      let t = Eio_brr.G.request_animation_frame () in
      print "frame: %b" (t >= 0.));
  test "G.request_animation_frame cancelled" (fun () ->
      print "first: %s"
        (Fiber.first
           (fun () ->
             ignore (Eio_brr.G.request_animation_frame () : float);
             "frame")
           (fun () -> "other")));
  test "Ev.next on a button" (fun () ->
      let b = El.button [] in
      El.append_children (Document.body G.document) [ b ];
      Fiber.both
        (fun () ->
          ignore (Eio_brr.Ev.next Ev.click (El.as_target b));
          print "clicked")
        (fun () -> El.click b));
  test "Fetch.url" (fun () ->
      let status, text = fetch_text "hello.txt" in
      print "status: %d, text: %s" status text);
  test "Fetch.url cancelled, with the signal" (fun () ->
      let abort = Abort.controller () in
      let init = Fetch.Request.init ~signal:(Abort.signal abort) () in
      print "first: %s"
        (Fiber.first
           (fun () ->
             ignore (fetch_text ~abort ~init "slow?id=fetch");
             "response")
           (fun () ->
             Eio_brr.G.set_timeout ~ms:100;
             "timeout"));
      check_aborted "fetch");
  test "Blob.text" (fun () ->
      let b = Blob.of_jstr (Jstr.v "hello") in
      print "text: %s" (Jstr.to_string (Eio_brr.Blob.text b)));
  test "uncaught exception without exit" (fun () ->
      (* The exception is reported with console.error, and the other
         fibers keep running. *)
      Eio_brr.start (fun () -> failwith "boom");
      Eio_brr.G.set_timeout ~ms:10;
      print "still running")

let () =
  Eio_brr.start (fun () ->
      main ();
      print "done")
