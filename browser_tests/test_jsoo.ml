(* Tests of js_of_ocaml-eio in a browser (see run.js). *)

open Eio.Std
open Js_of_ocaml
open Js_of_ocaml_eio

let print fmt = Printf.printf (fmt ^^ "\n%!")

let test name f =
  print "* %s" name;
  match f () with
  | () -> ()
  | exception ex -> print "unexpected exception: %s" (Printexc.to_string ex)

(* Wait for the server to see the client give up on request /slow?id=id *)
let check_aborted id =
  let rec loop n =
    let r = XmlHttpRequest.get ("aborted?id=" ^ id) in
    if r.content = "true" then true
    else if n = 0 then false
    else (
      Eio_js.sleep 0.05;
      loop (n - 1))
  in
  print "server saw the request aborted: %b" (loop 100)

let main () =
  (* Called while the page is loading, from the script in its <head>
     (with Wasm, the program may only start later) *)
  test "domContentLoaded" (fun () ->
      Eio_js_events.domContentLoaded ();
      print "document parsed: %b"
        (Js.to_string Dom_html.document##.readyState <> "loading"));
  test "request_animation_frame" (fun () ->
      Eio_js_events.request_animation_frame ();
      print "frame");
  test "request_animation_frame cancelled" (fun () ->
      print "first: %s"
        (Fiber.first
           (fun () ->
             Eio_js_events.request_animation_frame ();
             "frame")
           (fun () -> "other")));
  test "Js_events.click on a button" (fun () ->
      let b = Dom_html.createButton Dom_html.document in
      Dom.appendChild Dom_html.document##.body b;
      Fiber.both
        (fun () ->
          let _ : Dom_html.mouseEvent Js.t = Eio_js_events.click b in
          print "clicked")
        (fun () -> b##click));
  test "File.readAsText" (fun () ->
      let blob = File.blob_from_string "hello" in
      print "text: %s" (Js.to_string (File.readAsText blob)));
  test "File.readAsDataURL" (fun () ->
      let blob = File.blob_from_string ~contentType:"text/plain" "hello" in
      print "data URL: %s" (Js.to_string (File.readAsDataURL blob)));
  test "File.readAsText cancelled" (fun () ->
      let blob = File.blob_from_string "hello" in
      print "first: %s"
        (Fiber.first
           (fun () -> Js.to_string (File.readAsText blob))
           (fun () -> "cancelled"));
      Eio_js.sleep 0.05;
      print "no late callback");
  test "XmlHttpRequest.get" (fun () ->
      let r = XmlHttpRequest.get "hello.txt" in
      print "code: %d, content: %s" r.code r.content);
  test "XmlHttpRequest.get missing file" (fun () ->
      let r = XmlHttpRequest.get "missing.txt" in
      print "code: %d" r.code);
  test "XmlHttpRequest check_headers" (fun () ->
      match
        XmlHttpRequest.perform_raw_url
          ~check_headers:(fun code _ -> code <> 200)
          "hello.txt"
      with
      | _ -> print "unexpected success"
      | exception XmlHttpRequest.Wrong_headers (code, _) ->
          print "Wrong_headers %d" code);
  test "XmlHttpRequest cancelled" (fun () ->
      print "first: %s"
        (Fiber.first
           (fun () ->
             ignore (XmlHttpRequest.get "slow?id=xhr");
             "response")
           (fun () ->
             Eio_js.sleep 0.1;
             "timeout"));
      check_aborted "xhr");
  test "Eio_promise.await on a fetch" (fun () ->
      let p : Js.Unsafe.any Promise.t =
        Js.Unsafe.global##fetch (Js.string "hello.txt")
      in
      let r = Eio_promise.await p in
      print "status: %d" (Js.Unsafe.get r "status"));
  test "uncaught exception without exit" (fun () ->
      (* The exception is reported with console.error, and the other
         fibers keep running. *)
      Eio_js.start (fun () -> failwith "boom");
      Eio_js.sleep 0.01;
      print "still running")

let () =
  Eio_js.start (fun () ->
      main ();
      print "done")
