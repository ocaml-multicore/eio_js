(* Js_of_ocaml library
 * http://www.ocsigen.org/js_of_ocaml/
 * Copyright (C) 2011 Pierre Chambart
 * Laboratoire PPS - CNRS Université Paris Diderot
 *
 * This program is free software; you can redistribute it and/or modify
 * it under the terms of the GNU Lesser General Public License as published by
 * the Free Software Foundation, with linking exception;
 * either version 2.1 of the License, or (at your option) any later version.
 *
 * This program is distributed in the hope that it will be useful,
 * but WITHOUT ANY WARRANTY; without even the implied warranty of
 * MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
 * GNU Lesser General Public License for more details.
 *
 * You should have received a copy of the GNU Lesser General Public License
 * along with this program; if not, write to the Free Software
 * Foundation, Inc., 59 Temple Place - Suite 330, Boston, MA 02111-1307, USA.
 *)

let () = Wakeup.install ()

open Js_of_ocaml
open Js
open Dom
open File

let read_with_filereader (fileReader : fileReader t constr) kind file =
  Eio_js_backend.await
    ~setup:(fun ~resolve ~reject ->
      let reader = new%js fileReader in
      reader##.onload :=
        handler (fun _ ->
            (match Opt.to_option (CoerceTo.string reader##.result) with
            | None ->
                reject (Failure "FileReader: unexpected non-string result")
            | Some s -> resolve s);
            Js._false);
      reader##.onerror :=
        handler (fun _ ->
            let err = reader##.error in
            let exn =
              if Js.instanceof err Js.error_constr then
                Js.Js_error.Exn (Js.Js_error.of_error (Obj.magic err))
              else Failure "FileReader error"
            in
            reject exn;
            Js._false);
      (* The reader is not exposed, so only [cancel] below aborts it.
         Still, do not leave the fiber suspended forever if the read is
         aborted otherwise. *)
      reader##.onabort :=
        handler (fun _ ->
            reject (Failure "FileReader: aborted");
            Js._false);
      (match kind with
      | `BinaryString -> reader##readAsBinaryString file
      | `Text -> reader##readAsText file
      | `Text_withEncoding e -> reader##readAsText_withEncoding file e
      | `DataURL -> reader##readAsDataURL file);
      reader)
    ~cancel:(fun reader ->
      reader##.onload := Dom.no_handler;
      reader##.onerror := Dom.no_handler;
      reader##.onabort := Dom.no_handler;
      reader##abort)

let reader kind file = read_with_filereader fileReader kind file
let readAsBinaryString file = reader `BinaryString file
let readAsText file = reader `Text file
let readAsText_withEncoding file e = reader (`Text_withEncoding e) file
let readAsDataURL file = reader `DataURL file
