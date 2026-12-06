open Js_of_ocaml

let lrcompile text start =
  let start = Js.Opt.case start (fun () -> None) (fun s -> match Js.to_string s with "" -> None | s -> Some s) in
  let reply = match Lrui.Editor.compile ?start (Js.to_string text) with Ok j -> `Assoc [ ("ok", j) ] | Error m -> `Assoc [ ("error", `String m) ] in
  Js.string (Yojson.Safe.to_string reply)

let () =
  Js.export "lrcompile" (Js.wrap_callback lrcompile);
  if Lrui.Dom.has_document () && Lrui.Dom.defined (Lrui.Dom.byid "examples") then Lrui.Editor.start ()
