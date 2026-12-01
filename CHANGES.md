## unreleased

Initial release.

- `eio_js_backend`: an Eio scheduler for JavaScript environments
  (js_of_ocaml with `--effects=cps` or `--effects=double-translation`,
  and wasm_of_ocaml with `--effects=cps`).
- `eio_brr`: Eio variants of Brr functions, which return directly
  instead of returning a future.
- `js_of_ocaml-eio`: an Eio counterpart of `js_of_ocaml-lwt`, with
  `Eio_promise` to convert between Eio fibers and JavaScript promises.
