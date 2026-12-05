open Dom

let ( % ) = J.( % )

type fig = { mutable k : int; n : int; hold : int; mutable wait : int; mutable fresh : bool; mutable paint : fig -> unit }
type t = { choose : int -> unit; step : int -> unit; pause : bool -> unit; seek : int -> int -> unit; figures : unit -> fig list }
type shape = Cap of { x : float; y : float; x2 : float; y2 : float; r : float } | Poly of (float * float) array
type centre = { cx : float; cy : float; rx : float; ry : float }

let palette = [| "#f4b04a"; "#f2706c"; "#a868c8"; "#6c70f0"; "#62b266" |]

let still () =
  defined (get window "matchMedia")
  && to_bool (get (call window "matchMedia" [ str "(prefers-reduced-motion: reduce)" ]) "matches")

let split_on s sep =
  let n = String.length sep in
  let rec go acc start i =
    if i + n > String.length s then List.rev (String.sub s start (String.length s - start) :: acc)
    else if String.sub s i n = sep then go (String.sub s start (i - start) :: acc) (i + n) (i + n)
    else go acc start (i + 1)
  in
  go [] 0 0

let contains s sub = List.length (split_on s sub) > 1
let ends_with s suf = String.length s >= String.length suf && String.sub s (String.length s - String.length suf) (String.length suf) = suf
let starts_with s pre = String.length s >= String.length pre && String.sub s 0 (String.length pre) = pre

let replace_first s a b =
  match split_on s a with x :: rest when rest <> [] -> x ^ b ^ String.concat a rest | _ -> s

let numbered c s = String.length s > 1 && s.[0] = c && String.for_all (fun ch -> ch >= '0' && ch <= '9') (String.sub s 1 (String.length s - 1))
let suffix s = int_of_string_opt (String.sub s 1 (String.length s - 1))
let terminal w = w <> "" && w.[0] >= 'A' && w.[0] <= 'Z' && String.for_all (fun c -> (c >= 'A' && c <= 'Z') || (c >= '0' && c <= '9') || c = '_') w
let tok t = el "span" ~cls:"tt" ~text:(String.lowercase_ascii t)
let nt n = el "span" ~cls:"nt" ~text:n
let italic s = el "i" ~text:s

let line ?cls parts =
  let p = el "span" ~cls:(match cls with Some c -> "l " ^ c | None -> "l") in
  append_all p parts;
  p

let words text =
  let s = el "span" in
  List.iteri
    (fun i w ->
      if i > 0 then append s (txt " ");
      if w = "->" then append s (txt "→")
      else if w = "ε" || w = "•" then append s (txt w)
      else if terminal w then append s (tok w)
      else append s (nt w))
    (String.split_on_char ' ' text);
  s

let graph_of sv = match first sv "g.graph" with Some g -> g | None -> Option.get (first sv "g")

let mount ?(scale = 1.45) box j =
  set_html box (J.str (j % "svg"));
  match first box "svg" with
  | None -> None
  | Some sv ->
      remove_attr sv "width";
      remove_attr sv "height";
      let vb = List.filter_map float_of_string_opt (String.split_on_char ' ' (Option.value ~default:"" (attr sv "viewBox"))) in
      (match vb with [ _; _; w; _ ] -> style sv "width" (Printf.sprintf "%dpx" (Float.to_int (Float.round (w *. scale)))) | _ -> ());
      List.iter
        (fun t ->
          let p = get t "parentNode" in
          let c = Option.value ~default:"" (attr p "class") in
          if tag p = "g" && (contains c "node" || contains c "edge" || contains c "graph") then set_attr p "data-name" (text t))
        (all sv "title");
      List.iter (fun t -> ignore (call (get t "parentNode") "removeChild" [ t ])) (all sv "g.node > title, g.edge > title, g.graph > title");
      Some sv

let translate t =
  match split_on t "translate(" with
  | [ _ ] | [] -> None
  | _ :: rest :: _ -> (
      let inner = match String.index_opt rest ')' with Some i -> String.sub rest 0 i | None -> rest in
      match List.filter_map float_of_string_opt (String.split_on_char ' ' (String.map (fun c -> if c = ',' then ' ' else c) inner)) with
      | [ x; y ] -> Some (x, y)
      | [ x ] -> Some (x, 0.)
      | _ -> None)

let fit ?(scale = 1.45) sv layer =
  let numbers s = List.filter_map float_of_string_opt (String.split_on_char ' ' (String.map (fun c -> if c = ',' then ' ' else c) s)) in
  match numbers (Option.value ~default:"" (attr sv "viewBox")) with
  | [ vx; vy; vw; vh ] ->
      let tx, ty =
        match translate (Option.value ~default:"" (attr (graph_of sv) "transform")) with Some t -> t | None -> (0., 0.)
      in
      let b = call layer "getBBox" [] in
      let f k = to_float (get b k) in
      if f "width" > 0. then begin
        let m = 3. in
        let x0 = Float.min vx (f "x" +. tx -. m) and y0 = Float.min vy (f "y" +. ty -. m) in
        let x1 = Float.max (vx +. vw) (f "x" +. f "width" +. tx +. m) and y1 = Float.max (vy +. vh) (f "y" +. f "height" +. ty +. m) in
        set_attr sv "viewBox" (Printf.sprintf "%.2f %.2f %.2f %.2f" x0 y0 (x1 -. x0) (y1 -. y0));
        style sv "width" (Printf.sprintf "%dpx" (Float.to_int (Float.round ((x1 -. x0) *. scale))))
      end
  | _ -> ()

let centre sv id =
  let g = call sv "getElementById" [ str id ] in
  if not (defined g) then None
  else
    match all g "ellipse" with
    | [] -> (
        match first g "polygon" with
        | None -> None
        | Some poly ->
            let b = call poly "getBBox" [] in
            let f k = to_float (get b k) in
            Some { cx = f "x" +. (f "width" /. 2.); cy = f "y" +. (f "height" /. 2.); rx = f "width" /. 2.; ry = f "height" /. 2. })
    | es ->
        let l = List.nth es (List.length es - 1) in
        let mx k = List.fold_left (fun m e -> Float.max m (num_attr e k)) 0. es in
        Some { cx = num_attr l "cx"; cy = num_attr l "cy"; rx = mx "rx"; ry = mx "ry" }

let links sv =
  List.filter_map
    (fun g -> match split_on (Option.value ~default:"" (attr g "data-name")) "->" with [ a; b ] -> Some (a, b) | _ -> None)
    (all sv "g.edge")

let distance shapes pad px py =
  List.fold_left
    (fun best s ->
      match s with
      | Poly poly ->
          let n = Array.length poly and inside = ref true and sign = ref 0 and m = ref infinity in
          for q = 0 to n - 1 do
            let ax, ay = poly.(q) and bx, by = poly.((q + 1) mod n) in
            let cr = ((bx -. ax) *. (py -. ay)) -. ((by -. ay) *. (px -. ax)) in
            if cr <> 0. then begin
              let sg = if cr > 0. then 1 else -1 in
              if !sign = 0 then sign := sg else if sg <> !sign then inside := false
            end;
            let ex = bx -. ax and ey = by -. ay in
            let el = (ex *. ex) +. (ey *. ey) in
            let t = if el > 0. then Float.max 0. (Float.min 1. ((((px -. ax) *. ex) +. ((py -. ay) *. ey)) /. el)) else 0. in
            let fx = ax +. (t *. ex) -. px and fy = ay +. (t *. ey) -. py in
            m := Float.min !m (Float.sqrt ((fx *. fx) +. (fy *. fy)))
          done;
          Float.min best ((if !inside then -. !m else !m) -. pad)
      | Cap c ->
          let dx = c.x2 -. c.x and dy = c.y2 -. c.y in
          let l = (dx *. dx) +. (dy *. dy) in
          let t = if l > 0. then Float.max 0. (Float.min 1. ((((px -. c.x) *. dx) +. ((py -. c.y) *. dy)) /. l)) else 0. in
          let qx = c.x +. (t *. dx) -. px and qy = c.y +. (t *. dy) -. py in
          Float.min best (Float.sqrt ((qx *. qx) +. (qy *. qy)) -. c.r -. pad))
    infinity shapes

let contour shapes pad =
  let x0 = ref infinity and y0 = ref infinity and x1 = ref neg_infinity and y1 = ref neg_infinity in
  List.iter
    (function
      | Cap c ->
          let r = c.r +. pad +. 6. in
          x0 := Float.min !x0 (Float.min c.x c.x2 -. r);
          y0 := Float.min !y0 (Float.min c.y c.y2 -. r);
          x1 := Float.max !x1 (Float.max c.x c.x2 +. r);
          y1 := Float.max !y1 (Float.max c.y c.y2 +. r)
      | Poly _ -> ())
    shapes;
  if !x0 = infinity then ""
  else begin
    let h = 2. in
    let nx = int_of_float (Float.ceil ((!x1 -. !x0) /. h)) + 1 and ny = int_of_float (Float.ceil ((!y1 -. !y0) /. h)) + 1 in
    let v = Array.init nx (fun i -> Array.init ny (fun j -> distance shapes pad (!x0 +. (Float.of_int i *. h)) (!y0 +. (Float.of_int j *. h)))) in
    let pts = Hashtbl.create 256 and segs = Hashtbl.create 256 and order = ref [] in
    let at key ax ay va bx by vb =
      if not (Hashtbl.mem pts key) then begin
        let t = va /. (va -. vb) in
        Hashtbl.replace pts key (ax +. (t *. (bx -. ax)), ay +. (t *. (by -. ay)))
      end;
      key
    in
    let add a b =
      match Hashtbl.find_opt segs a with
      | Some l -> Hashtbl.replace segs a (l @ [ b ])
      | None -> Hashtbl.replace segs a [ b ]; order := a :: !order
    in
    let join a b = add a b; add b a in
    for i = 0 to nx - 2 do
      for j = 0 to ny - 2 do
        let a = v.(i).(j) and b = v.(i + 1).(j) and c = v.(i + 1).(j + 1) and d = v.(i).(j + 1) in
        let k = (if a < 0. then 1 else 0) lor (if b < 0. then 2 else 0) lor (if c < 0. then 4 else 0) lor if d < 0. then 8 else 0 in
        if k <> 0 && k <> 15 then begin
          let x = !x0 +. (Float.of_int i *. h) and y = !y0 +. (Float.of_int j *. h) in
          let top () = at (Printf.sprintf "h%d,%d" i j) x y a (x +. h) y b in
          let right () = at (Printf.sprintf "v%d,%d" (i + 1) j) (x +. h) y b (x +. h) (y +. h) c in
          let bottom () = at (Printf.sprintf "h%d,%d" i (j + 1)) x (y +. h) d (x +. h) (y +. h) c in
          let left () = at (Printf.sprintf "v%d,%d" i j) x y a x (y +. h) d in
          match k with
          | 1 | 14 -> let l = left () in join l (top ())
          | 2 | 13 -> let t = top () in join t (right ())
          | 3 | 12 -> let l = left () in join l (right ())
          | 4 | 11 -> let r = right () in join r (bottom ())
          | 6 | 9 -> let t = top () in join t (bottom ())
          | 7 | 8 -> let l = left () in join l (bottom ())
          | 5 ->
              let l = left () in
              join l (top ());
              let r = right () in
              join r (bottom ())
          | 10 ->
              let t = top () in
              join t (right ());
              let b = bottom () in
              join b (left ())
          | _ -> ()
        end
      done
    done;
    let seen = Hashtbl.create 256 and loops = ref [] in
    List.iter
      (fun s ->
        if not (Hashtbl.mem seen s) then begin
          let loop = ref [] and prev = ref None and cur = ref (Some s) in
          let continue () = match !cur with Some c -> not (Hashtbl.mem seen c) | None -> false in
          while continue () do
            let c = Option.get !cur in
            Hashtbl.replace seen c ();
            loop := Hashtbl.find pts c :: !loop;
            let next =
              match Hashtbl.find segs c with
              | a :: rest -> if Some a = !prev then (match rest with b :: _ -> Some b | [] -> None) else Some a
              | [] -> None
            in
            prev := Some c;
            cur := next
          done;
          if List.length !loop > 2 then loops := Array.of_list (List.rev !loop) :: !loops
        end)
      (List.rev !order);
    let smooth lp =
      let n = Array.length lp in
      Array.concat
        (List.init n (fun i ->
             let px, py = lp.(i) and rx, ry = lp.((i + 1) mod n) in
             [| ((0.75 *. px) +. (0.25 *. rx), (0.75 *. py) +. (0.25 *. ry)); ((0.25 *. px) +. (0.75 *. rx), (0.25 *. py) +. (0.75 *. ry)) |]))
    in
    String.concat ""
      (List.rev_map
         (fun lp ->
           let lp = smooth (smooth lp) in
           "M" ^ String.concat "L" (Array.to_list (Array.map (fun (x, y) -> Printf.sprintf "%.1f,%.1f" x y) lp)) ^ "Z")
         !loops)
  end

let blob sv ids pad colour =
  let set = Hashtbl.create 16 in
  List.iter (fun i -> Hashtbl.replace set i ()) ids;
  let shapes = ref [] in
  List.iter
    (fun i -> match centre sv i with Some c -> shapes := Cap { x = c.cx; y = c.cy; x2 = c.cx; y2 = c.cy; r = Float.max c.rx (c.ry *. 0.9) } :: !shapes | None -> ())
    ids;
  let kids = Hashtbl.create 16 and order = ref [] in
  List.iter
    (fun (a, b) ->
      if Hashtbl.mem set a && Hashtbl.mem set b then
        match (centre sv a, centre sv b) with
        | Some ca, Some cb ->
            shapes := Cap { x = ca.cx; y = ca.cy; x2 = cb.cx; y2 = cb.cy; r = Float.min ca.rx cb.rx *. 0.8 } :: !shapes;
            (match Hashtbl.find_opt kids a with
            | Some (p, l) -> Hashtbl.replace kids a (p, cb :: l)
            | None -> Hashtbl.replace kids a (ca, [ cb ]); order := a :: !order)
        | _ -> ())
    (links sv);
  List.iter
    (fun a ->
      let p, l = Hashtbl.find kids a in
      if List.length l >= 2 then begin
        let lo = List.sort (fun u v -> compare u.cx v.cx) l in
        let lst = List.nth lo (List.length lo - 1) in
        shapes := Poly [| (p.cx, p.cy); ((List.hd lo).cx, (List.hd lo).cy); (lst.cx, lst.cy) |] :: !shapes
      end)
    !order;
  if !shapes = [] then None
  else Some (Dom.svg "path" [ ("class", "blob"); ("d", contour (List.rev !shapes) pad); ("fill", colour); ("stroke", colour); ("fill-rule", "nonzero") ])

let layer sv =
  let g = graph_of sv in
  let l = Dom.svg "g" [ ("class", "blobs") ] in
  ignore (call g "insertBefore" [ l; (match first g "g.node, g.edge" with Some a -> a | None -> null) ]);
  l

let draw still g =
  match first g "path" with
  | Some path when defined (get path "getTotalLength") && not still ->
      let head = first g "polygon" in
      let l = to_float (call path "getTotalLength" []) in
      let ps = get path "style" in
      set ps "transition" (str "none");
      set ps "strokeDasharray" (str (Printf.sprintf "%f %f" l l));
      set ps "strokeDashoffset" (str (Printf.sprintf "%f" l));
      Option.iter (fun h -> style h "transition" "none"; style h "opacity" "0") head;
      ignore (call path "getBoundingClientRect" []);
      set ps "transition" (str "stroke-dashoffset 0.6s cubic-bezier(0.45, 0, 0.2, 1)");
      set ps "strokeDashoffset" (str "0");
      Option.iter (fun h -> style h "transition" "opacity 0.2s ease 0.5s"; style h "opacity" "1") head;
      timeout 700 (fun () ->
          set ps "transition" (str "");
          set ps "strokeDasharray" (str "");
          set ps "strokeDashoffset" (str ""))
  | _ -> ()

let card =
  lazy
    (match first document ".plates-card" with
    | Some c -> c
    | None ->
        let c = el "div" ~cls:"plates-card" in
        append (get document "body") c;
        c)

let active : (string -> node -> bool) option ref = ref None
let timer = ref None
let on_move = ref (fun (_ : node) -> ())
let on_click = ref (fun (_ : node) -> ())

let () =
  if has_document () then
    on document "keydown" (fun e -> match !active with Some f -> if f (key e) (target e) then prevent e | None -> ())

let create ?(scale = 1.45) ?select ?(tick = 1250) root (p : J.t) =
  let still = still () in
  let paused = ref still and figs = ref [] and current = ref 0 in
  let digits = J.int (p % "digits") in
  let num s = Printf.sprintf "%0*d" digits s in
  let distance = J.ints (p % "frontier" % "distance") in
  let dist s = if s >= 0 && s < Array.length distance then distance.(s) else -1 in
  let cases = Array.of_list (J.list (p % "cases")) in
  let draw = draw still in
  let card = Lazy.force card in
  let items s x y =
    clear card;
    append card (el "div" ~cls:"h" ~text:("state " ^ num s));
    List.iter
      (fun it ->
        let d = el "div" in
        (match split_on (J.str it) ",  " with
        | head :: rest ->
            append d (words (replace_first head " → " " -> "));
            (match rest with
            | la :: _ ->
                let dflt = ends_with la " by default" in
                let set = if dflt then String.trim (String.sub la 0 (String.length la - 11)) else la in
                append d (txt ",  {");
                let set = String.concat "" (String.split_on_char '{' (String.concat "" (String.split_on_char '}' set))) in
                List.iteri
                  (fun i t ->
                    if i > 0 then append d (txt ", ");
                    append d (if t = "any" then italic "any" else tok t))
                  (split_on set ", ");
                append d (txt "}");
                if dflt then append d (el "span" ~cls:"dim" ~text:"  by default")
            | [] -> ())
        | [] -> ());
        append card d)
      (J.list (J.nth (p % "items") s));
    if dist s >= 0 then append card (el "div" ~cls:"dim" ~text:(Printf.sprintf "distance %d" (dist s)));
    style card "display" "block";
    let w = to_float (get card "offsetWidth") and hh = to_float (get card "offsetHeight") in
    let iw = to_float (get window "innerWidth") and ih = to_float (get window "innerHeight") in
    style card "left" (Printf.sprintf "%fpx" (Float.min (iw -. w -. 8.) (x +. 14.)));
    style card "top" (Printf.sprintf "%fpx" (if y +. hh +. 20. > ih then y -. hh -. 10. else y +. 16.))
  in
  if not (defined (get root "__plates")) then begin
    set root "__plates" (bool true);
    on root "mousemove" (fun e -> !on_move e);
    on root "mouseleave" (fun _ -> style card "display" "none");
    on root "click" (fun e -> !on_click e)
  end;
  on_move :=
    (fun e ->
      let state =
        match closest (target e) "g.node" with
        | Some g -> List.find_map (fun c -> if numbered 'q' c then suffix c else None) (String.split_on_char ' ' (Option.value ~default:"" (attr g "class")))
        | None -> None
      in
      match state with
      | Some s -> items s (to_float (get e "clientX")) (to_float (get e "clientY"))
      | None -> style card "display" "none");
  clear root;
  add_class root "plates";
  let choose_ref = ref (fun (_ : int) -> ()) in
  let overview = ref None in
  (match p % "automaton" with
  | `Null -> ()
  | auto -> (
      let row0 = el "div" ~cls:"row" in
      append root row0;
      let f0 = el "figure" ~cls:"fig" and b0 = el "div" in
      append f0 b0;
      append row0 f0;
      match mount ~scale b0 auto with
      | None -> ()
      | Some sv0 ->
          let cap0 = el "figcaption" ~cls:"cap" in
          append f0 cap0;
          let levels =
            List.sort_uniq compare
              (List.filter_map
                 (fun g ->
                   let i = id g in
                   if numbered 'q' i then match suffix i with Some s when dist s >= 0 -> Some (dist s) | _ -> None else None)
                 (all sv0 "g.node"))
          in
          let levels = Array.of_list levels in
          let errs = Hashtbl.create 16 in
          List.iter (fun s -> Hashtbl.replace errs (J.int s) ()) (J.list (p % "errors"));
          let settled = List.map (fun x -> J.int (J.nth x 2)) (J.list (p % "frontier" % "settled")) in
          let paint x =
            let d = levels.(x.k) in
            let errs_now = ref 0 in
            List.iter
              (fun g ->
                let i = id g in
                if numbered 'd' i then begin
                  let l = Option.value ~default:0 (suffix i) in
                  toggle g "front" (l = d);
                  toggle g "future" (l > d)
                end
                else if numbered 'q' i then begin
                  let s = Option.value ~default:0 (suffix i) in
                  let at = dist s in
                  toggle g "future" (at < 0 || at > d);
                  toggle g "on" (at >= 0 && at <= d);
                  toggle g "front" (at = d);
                  toggle g "picked" (Array.length cases > 0 && J.int (cases.(!current) % "state") = s);
                  if at = d && Hashtbl.mem errs s then incr errs_now
                end)
              (all sv0 "g.node");
            List.iter
              (fun g ->
                let i = id g in
                match String.index_opt i '_' with
                | Some u when String.length i > 1 && i.[0] = 'a' -> (
                    match (int_of_string_opt (String.sub i 1 (u - 1)), int_of_string_opt (String.sub i (u + 1) (String.length i - u - 1))) with
                    | Some sa, Some sb ->
                        let a = dist sa and b = dist sb in
                        let was = has_class g "future" in
                        let fut = a < 0 || b < 0 || a > d || b > d in
                        toggle g "future" fut;
                        toggle g "path" ((not fut) && b = d && a < d);
                        if was && (not fut) && x.fresh then draw g
                    | _ -> ())
                | _ -> ())
              (all sv0 "g.edge");
            clear cap0;
            let n = List.length (List.filter (fun l -> l <= d) settled) in
            append cap0
              (line
                 [
                   txt "(a) the shortest-path tree of the second search at distance ";
                   italic "d";
                   txt (Printf.sprintf " = %d: %d of %d pairs (" d n (List.length settled));
                   italic "s";
                   txt ", ";
                   italic "z";
                   txt
                     (") settled"
                     ^ if !errs_now > 0 then Printf.sprintf ", %d error state%s reached" !errs_now (if !errs_now > 1 then "s" else "") else "");
                 ])
          in
          let n = Array.length levels in
          if n > 0 then begin
            let o = { k = (if still then n - 1 else 0); n; hold = 3; wait = 0; fresh = false; paint } in
            overview := Some o;
            List.iter
              (fun g ->
                style g "cursor" "pointer";
                on g "click" (fun e ->
                    ignore (call e "stopPropagation" []);
                    match suffix (id g) with
                    | Some s -> Array.iteri (fun i c -> if J.int (c % "state") = s then !choose_ref i) cases
                    | None -> ()))
              (all sv0 "g.node.errstate");
            figs := [ o ]
          end));
  let bar = el "div" ~cls:"bar" in
  append root bar;
  let pick = el "select" in
  set_attr pick "aria-label" "error state";
  Array.iteri
    (fun i c ->
      let o = el "option" ~text:(num (J.int (c % "state")) ^ "  —  " ^ String.lowercase_ascii (String.concat " " (J.strings (c % "tokens")))) in
      set o "value" (int i);
      append pick o)
    cases;
  let lab = el "label" ~text:"Error state " in
  append lab pick;
  append bar lab;
  let hint = el "span" ~cls:"hint" ~text:(if still then "paused: arrows step" else "click to pause, arrows step") in
  append bar hint;
  let plate = el "div" in
  append root plate;
  let repaint x = x.fresh <- true; x.paint x; x.fresh <- false in
  let star_view box cap key_ref st =
    let key = Option.map (fun st -> J.str (st % "star")) st in
    if key <> !key_ref then begin
      key_ref := key;
      clear box;
      clear cap;
      match (key, st) with
      | Some key, Some st when not (J.null (p % "stars" % key)) ->
          (match mount ~scale box (p % "stars" % key) with
          | Some sv ->
              List.iter draw (all sv "g.edge.used");
              timeout (if still then 0 else 650) (fun () -> Option.iter (fun g -> add_class g "on") (first sv "g.edge.goal"))
          | None -> ());
          let src = match String.split_on_char ':' key with s :: _ -> int_of_string s | [] -> 0 in
          append cap (line [ txt ("(d) the star of " ^ num src ^ " for "); words (J.str (st % "production")); txt ": its paths of interest" ])
      | _ -> ()
    end
  in
  let choose i =
    current := i;
    set pick "value" (int i);
    figs := (match !overview with Some o -> [ o ] | None -> []);
    clear plate;
    let c = cases.(i) in
    let steps = Array.of_list (J.list (c % "events" % "steps")) in
    let toks = Array.of_list (J.strings (c % "events" % "tokens")) in
    let row = el "div" ~cls:"row" in
    append plate row;
    let fa = el "figure" ~cls:"fig" and ba = el "div" in
    append fa ba;
    append row fa;
    let sva = mount ~scale ba (c % "replay") in
    let capa = el "figcaption" ~cls:"cap" in
    append fa capa;
    let born = Hashtbl.create 32 and gone = Hashtbl.create 32 in
    Array.iteri
      (fun k s ->
        List.iter (fun x -> let v = J.int (x % "visit") in if not (Hashtbl.mem born v) then Hashtbl.replace born v k) (J.list (s % "stack"));
        List.iter (fun x -> Hashtbl.replace gone (J.int (x % "visit")) k) (J.list (s % "popped")))
      steps;
    let top s = match J.last (s % "stack") with `Null -> -1 | x -> J.int (x % "visit") in
    (match sva with
    | None -> ()
    | Some sva ->
        let la = layer sva and colour = Hashtbl.create 8 and used = ref 0 and tiles = ref [] in
        Array.iteri
          (fun k s ->
            let popped = J.list (s % "popped") in
            if J.str (s % "kind") = "reduce" && popped <> [] then begin
              let prod = J.str (s % "production") in
              if not (Hashtbl.mem colour prod) then begin
                Hashtbl.replace colour prod palette.(!used mod Array.length palette);
                incr used
              end;
              match blob sva (List.map (fun x -> Printf.sprintf "v%d" (J.int (x % "visit"))) popped) 5. (Hashtbl.find colour prod) with
              | Some p ->
                  append la p;
                  tiles := (k, p) :: !tiles
              | None -> ()
            end)
          steps;
        fit ~scale sva la;
        let paint x =
          let k = x.k and s = steps.(x.k) in
          let kind = J.str (s % "kind") in
          let terminal = kind = "error" || kind = "exhausted" || kind = "accept" in
          List.iter (fun (t, e) -> toggle e "on" (t <= k); toggle e "hot" (t = k)) !tiles;
          let in_stack = Hashtbl.create 16 in
          List.iter (fun y -> Hashtbl.replace in_stack (J.int (y % "visit")) ()) (J.list (s % "stack"));
          List.iter
            (fun g ->
              remove_class g "future";
              remove_class g "cur";
              let i = id g in
              if i <> "err" && i <> "out" && i <> "acc" then
                match suffix i with
                | Some v ->
                    (match Hashtbl.find_opt born v with
                    | Some b when b > k -> add_class g "future"
                    | _ -> if Hashtbl.mem in_stack v && v = J.int (s % "visit") && not terminal then add_class g "cur");
                    style g "opacity" (match Hashtbl.find_opt gone v with Some gk when gk <= k -> "0.45" | _ -> "")
                | None -> ())
            (all sva "g.node");
          List.iter
            (fun g ->
              remove_class g "sel";
              remove_class g "future";
              remove_class g "path";
              match suffix (id g) with
              | Some e ->
                  let es = if e < Array.length steps then Some steps.(e) else None in
                  let ekind = match es with Some es -> J.str (es % "kind") | None -> "" in
                  if e > k then add_class g "future"
                  else begin
                    if e = k then add_class g "sel";
                    match es with
                    | Some es when Hashtbl.mem in_stack (top es) && ekind <> "error" && ekind <> "exhausted" && ekind <> "accept" -> add_class g "path"
                    | _ -> ()
                  end;
                  if e = k && x.fresh && ekind <> "error" then draw g
              | None -> ())
            (all sva "g.edge");
          clear capa;
          let cursor = J.int (s % "cursor") and pending = J.opt_int (s % "pending") in
          let rest = Array.to_list (Array.sub toks (min cursor (Array.length toks)) (max 0 (Array.length toks - cursor))) in
          let cfg =
            [ txt "⟨"; italic "σ"; txt (" = " ^ String.concat " " (List.map (fun y -> num (J.int (y % "state"))) (J.list (s % "stack"))) ^ ",  "); italic "w"; txt " = " ]
            @ (if rest = [] then [ txt "ε" ] else [])
            @ List.concat
                (List.mapi
                   (fun i t ->
                     let e = tok t in
                     if kind = "error" && cursor + i = J.int (s % "index") then style e "color" "#e0524d"
                     else if not (i = 0 && pending = Some cursor) then style e "color" "#8c8c8c";
                     if i > 0 then [ txt " "; e ] else [ e ])
                   rest)
            @ [ txt "⟩" ]
          in
          let a = italic "A" in
          let from = if k > 0 then J.int (J.last (steps.(k - 1) % "stack") % "state") else J.int (s % "state") in
          let rule =
            match kind with
            | "start" -> [ txt ("initial configuration in state " ^ num (J.int (s % "state"))) ]
            | "shift" -> [ a; txt (" ⊢ " ^ num (J.int (s % "from")) ^ " → " ^ num (J.int (s % "state")) ^ " on "); tok (J.str (s % "terminal")) ]
            | "reduce" ->
                let dflt = J.bool (s % "default") in
                [ a; txt (" ⊢ " ^ num from ^ " reduces "); words (J.str (s % "production")); txt (if dflt then " by default" else " on ") ]
                @ (match pending with Some pd when not dflt && pd < Array.length toks -> [ tok toks.(pd) ] | _ -> [])
                @ [ txt (",  goto " ^ num (J.int (s % "exposed" % "state")) ^ " → " ^ num (J.int (s % "goto"))) ]
            | "error" ->
                let bad = tok (J.str (s % "terminal")) in
                style bad "color" "#e0524d";
                [ txt (num (J.int (s % "state")) ^ " has no action on "); bad ]
            | "exhausted" -> [ txt ("the input is exhausted in state " ^ num (J.int (s % "state"))) ]
            | _ -> [ txt "accept" ]
          in
          append capa (line cfg);
          append capa (line ~cls:"dim" rule);
          append capa (line [ txt (Printf.sprintf "(b) replay, step %d of %d" k (Array.length steps - 1)) ])
        in
        let n = Array.length steps in
        figs := !figs @ [ { k = (if still then n - 1 else 0); n; hold = 3; wait = 0; fresh = false; paint } ]);
    let d = c % "derivation" in
    (match d % "graph" with
    | `Null -> ()
    | graph -> (
        let fb = el "figure" ~cls:"fig" and bb = el "div" in
        append fb bb;
        append row fb;
        match mount ~scale bb graph with
        | None -> ()
        | Some svb ->
            let capb = el "figcaption" ~cls:"cap" in
            append fb capb;
            let lb = layer svb and height = Hashtbl.create 16 in
            let dsteps = Array.of_list (J.list (d % "steps")) in
            Array.iter
              (fun st ->
                let sid = J.str (st % "id") in
                let h =
                  List.fold_left
                    (fun h n -> let n = J.str n in if n <> sid then match Hashtbl.find_opt height n with Some x -> max h x | None -> h else h)
                    0 (J.list (st % "nodes"))
                in
                Hashtbl.replace height sid (h + 1))
              dsteps;
            let colours = Hashtbl.create 8 and used = ref 0 and blobs = ref [] in
            Array.iteri
              (fun k st ->
                let prod = J.str (st % "production") in
                if not (Hashtbl.mem colours prod) then begin
                  Hashtbl.replace colours prod palette.(!used mod Array.length palette);
                  incr used
                end;
                let pad = 3. +. (5. *. Float.of_int (Hashtbl.find height (J.str (st % "id")) - 1)) in
                match blob svb (J.strings (st % "nodes")) pad (Hashtbl.find colours prod) with
                | Some p ->
                    ignore (call lb "insertBefore" [ p; get lb "firstChild" ]);
                    blobs := (k, p) :: !blobs
                | None -> ())
              dsteps;
            fit ~scale svb lb;
            let row2 = el "div" ~cls:"row" in
            append plate row2;
            let fc = el "figure" ~cls:"fig" and bc = el "div" in
            append fc bc;
            append row2 fc;
            let capc = el "figcaption" ~cls:"cap" in
            append fc capc;
            let star_key = ref None in
            let total = Array.length dsteps in
            let tokens = J.strings (c % "tokens") in
            let paint x =
              let k = x.k in
              let settled = Hashtbl.create 16 in
              Array.iteri (fun i st -> if i < k then Hashtbl.replace settled (J.str (st % "id")) ()) dsteps;
              List.iter (fun (b, e) -> toggle e "on" (b < k); toggle e "hot" (b = k - 1)) !blobs;
              let finished = k >= total in
              List.iter
                (fun g ->
                  let cls = String.split_on_char ' ' (Option.value ~default:"" (attr g "class")) in
                  let f =
                    if List.mem "step" cls then not (Hashtbl.mem settled (id g)) else if List.mem "root" cls then not finished else false
                  in
                  toggle g "future" f)
                (all svb "g.node");
              List.iter
                (fun g ->
                  match split_on (Option.value ~default:"" (attr g "data-name")) "->" with
                  | src :: _ ->
                      toggle g "future" (if src = "root" then not finished else starts_with src "n" && not (Hashtbl.mem settled src))
                  | [] -> ())
                (all svb "g.edge");
              clear capb;
              let st = if k > 0 then Some dsteps.(k - 1) else None in
              (match st with
              | Some st ->
                  let sup = el "sup" in
                  let prod = J.str (st % "production") in
                  append sup (nt (List.hd (String.split_on_char ' ' prod)));
                  append capb
                    (line
                       [
                         txt "edge fact ";
                         italic "A";
                         txt (" ⊢ " ^ num (J.int (st % "source")) ^ " →");
                         sup;
                         txt (" " ^ num (J.int (st % "target")) ^ " by ");
                         words prod;
                       ])
              | None ->
                  let rev = List.rev tokens in
                  let ws = List.rev (List.tl rev) in
                  append capb (line [ italic "w"; txt " = "; (if ws = [] then txt "ε" else tok (String.concat " " ws)); txt ", lookahead "; tok (List.hd rev) ]));
              let rivals = J.list (c % "rivals") in
              if rivals <> [] then begin
                let shown = List.filteri (fun i _ -> i < 3) rivals in
                append capb
                  (line ~cls:"dim"
                     ((txt "tie-break: " :: tok (String.concat " " tokens) :: List.concat_map (fun r -> [ txt " ≺ "; tok (String.concat " " (J.strings r)) ]) shown)
                     @ if List.length rivals > 3 then [ txt " ≺ …" ] else []))
              end
              else
                append capb
                  (line ~cls:"dim" [ txt (Printf.sprintf "no other word of length %d reaches state %s" (List.length tokens) (num (J.int (c % "state")))) ]);
              append capb (line [ txt (Printf.sprintf "(c) derivation, %d of %d edge facts settled" (min k total) total) ]);
              star_view bc capc star_key (match st with Some _ -> st | None -> if total > 0 then Some dsteps.(0) else None)
            in
            figs := !figs @ [ { k = (if still then total else 0); n = total + 1; hold = 3; wait = 0; fresh = false; paint } ]));
    List.iter repaint !figs;
    Option.iter (fun o -> o.paint o) !overview
  in
  choose_ref := choose;
  let advance x =
    if x.k < x.n - 1 then begin
      x.k <- x.k + 1;
      repaint x
    end
    else begin
      x.wait <- x.wait + 1;
      if x.wait >= x.hold then begin
        x.wait <- 0;
        x.k <- 0;
        repaint x
      end
    end
  in
  let step dlt =
    List.iter
      (fun x ->
        x.k <- max 0 (min (x.n - 1) (x.k + dlt));
        x.wait <- 0;
        repaint x)
      !figs
  in
  let set_paused b =
    paused := b;
    toggle root "paused" b;
    set_text hint (if b then "paused: arrows step, click to resume" else "click to pause, arrows step")
  in
  on_click := (fun e -> if closest (target e) ".fig" <> None then set_paused (not !paused));
  active :=
    Some
      (fun k t ->
        let tn = if defined t && defined (get t "tagName") then tag t else "" in
        if (not (to_bool (get root "isConnected"))) || tn = "input" || tn = "textarea" || tn = "select" then false
        else
          match k with
          | "ArrowRight" -> set_paused true; step 1; true
          | "ArrowLeft" -> set_paused true; step (-1); true
          | " " -> set_paused (not !paused); true
          | _ -> false);
  set_paused !paused;
  let best = ref 0 and score = ref (-1) in
  Array.iteri
    (fun i c ->
      let v = (J.length (c % "derivation" % "steps") * 100) + J.length (c % "tokens") in
      if v > !score then begin
        score := v;
        best := i
      end)
    cases;
  let best = Option.value ~default:!best select in
  if Array.length cases > 0 then choose best
  else append plate (el "p" ~cls:"cap" ~text:"every state of this automaton has an action on every lookahead it can meet");
  Option.iter clear_interval !timer;
  timer := Some (interval tick (fun () -> if not !paused then List.iter advance !figs));
  let seek i k =
    match List.nth_opt !figs i with
    | Some x ->
        x.k <- max 0 (min (x.n - 1) k);
        x.paint x
    | None -> ()
  in
  { choose; step; pause = set_paused; seek; figures = (fun () -> !figs) }
