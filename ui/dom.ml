open Js_of_ocaml

type node = Js.Unsafe.any

let global : node = Js.Unsafe.inject Js.Unsafe.global
let get (o : node) k : node = Js.Unsafe.get o (Js.string k)
let set (o : node) k (v : node) = Js.Unsafe.set o (Js.string k) v
let call (o : node) m (args : node list) : node = Js.Unsafe.meth_call o m (Array.of_list args)
let str s : node = Js.Unsafe.inject (Js.string s)
let int i : node = Js.Unsafe.inject i
let float f : node = Js.Unsafe.inject (Js.number_of_float f)
let bool b : node = Js.Unsafe.inject (Js.bool b)
let null : node = Js.Unsafe.inject Js.null
let defined (v : node) = not (Js.Unsafe.equals v Js.null)
let to_string (v : node) = Js.to_string (Js.Unsafe.coerce v)
let to_float (v : node) = Js.float_of_number (Js.Unsafe.coerce v)
let to_int v = int_of_float (to_float v)
let to_bool (v : node) = Js.to_bool (Js.Unsafe.coerce v)
let window = get global "window"
let document = get global "document"
let has_document () = defined document

let fn1 f : node = Js.Unsafe.inject (Js.wrap_callback f)
let fn0 f : node = Js.Unsafe.inject (Js.wrap_callback (fun () -> f ()))

let byid id = call document "getElementById" [ str id ]
let txt s = call document "createTextNode" [ str s ]

let el ?cls ?text tag =
  let e = call document "createElement" [ str tag ] in
  Option.iter (fun c -> set e "className" (str c)) cls;
  Option.iter (fun t -> set e "textContent" (str t)) text;
  e

let svg tag attrs =
  let e = call document "createElementNS" [ str "http://www.w3.org/2000/svg"; str tag ] in
  List.iter (fun (k, v) -> ignore (call e "setAttribute" [ str k; str v ])) attrs;
  e

let append p c = ignore (call p "appendChild" [ c ])
let append_all p cs = List.iter (append p) cs
let clear e = set e "textContent" (str "")
let set_text e s = set e "textContent" (str s)
let text e = to_string (get e "textContent")
let set_html e s = set e "innerHTML" (str s)

let classes e = get e "classList"
let add_class e c = ignore (call (classes e) "add" [ str c ])
let remove_class e c = ignore (call (classes e) "remove" [ str c ])
let has_class e c = to_bool (call (classes e) "contains" [ str c ])
let toggle e c b = if b then add_class e c else remove_class e c

let array (v : node) = List.init (to_int (get v "length")) (fun i -> Js.Unsafe.get v i)
let all e sel = array (call e "querySelectorAll" [ str sel ])

let first e sel =
  let r = call e "querySelector" [ str sel ] in
  if defined r then Some r else None

let attr e k =
  if not (defined (get e "getAttribute")) then None
  else
    let r = call e "getAttribute" [ str k ] in
    if defined r then Some (to_string r) else None

let set_attr e k v = ignore (call e "setAttribute" [ str k; str v ])
let remove_attr e k = ignore (call e "removeAttribute" [ str k ])
let id e = to_string (get e "id")
let style e k v = set (get e "style") k (str v)
let on e ev f = ignore (call e "addEventListener" [ str ev; fn1 f ])
let onclick e f = set e "onclick" (fn1 f)
let timeout ms f = ignore (call global "setTimeout" [ fn0 f; int ms ])
let interval ms f = call global "setInterval" [ fn0 f; int ms ]
let clear_interval t = ignore (call global "clearInterval" [ t ])
let key ev = to_string (get ev "key")
let target ev = get ev "target"
let prevent ev = ignore (call ev "preventDefault" [])

let closest e sel =
  if defined (get e "closest") then
    let r = call e "closest" [ str sel ] in
    if defined r then Some r else None
  else None

let tag e = String.lowercase_ascii (to_string (get e "tagName"))
let num_attr e k = match attr e k with Some v -> (try float_of_string v with _ -> 0.) | None -> 0.

let obj fields : node = Js.Unsafe.obj (Array.of_list fields)
let parse_json s = call (get global "JSON") "parse" [ str s ]
let log s = ignore (call (get global "console") "log" [ str s ])
