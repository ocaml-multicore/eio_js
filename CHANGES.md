## 0.1.0 (2026-12-01)

Initial release.

- `eio_js_backend`: an Eio scheduler for JavaScript environments
  (js_of_ocaml with `--effects=cps` or `--effects=double-translation`,
  and wasm_of_ocaml with `--effects=cps`).
- `eio_brr`: Eio variants of Brr functions, which return directly
  instead of returning a future.
- `js_of_ocaml-eio`: an Eio counterpart of `js_of_ocaml-lwt`, with
  `Eio_promise` to convert between Eio fibers and JavaScript promises.

Uncaught exceptions in fibers are passed to a handler
(`Eio_js_backend.set_uncaught_exception_handler`). With `Eio_brr` and
`Js_of_ocaml_eio`, the default handler outputs the exception and exits
the program with status 2 when possible (under Node.js, for instance).
In a browser, the exception is only output (as "Fatal error: …") and
the program keeps running: it is not thrown to JavaScript, so
`window.onerror` and error reporting tools do not see it. Set your own
handler to report it.
