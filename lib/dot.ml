include Lrcore.Graph

exception Missing of string

let executable () = match Sys.getenv_opt "LRDIAG_DOT" with Some p when p <> "" -> p | _ -> "dot"

let locate prog =
  if String.contains prog '/' then if Sys.file_exists prog then Some prog else None
  else
    let path = Option.value ~default:"" (Sys.getenv_opt "PATH") in
    List.find_map
      (fun d ->
        let f = Filename.concat (if d = "" then "." else d) prog in
        if Sys.file_exists f && not (Sys.is_directory f) then Some f else None)
      (String.split_on_char ':' path)

let available () = locate (executable ()) <> None

let fontdir =
  lazy
    (let dir = Filename.concat (Filename.get_temp_dir_name ()) (Printf.sprintf "lrdiag-fonts-%d" (Unix.getpid ())) in
     (try Unix.mkdir dir 0o700 with Unix.Unix_error (Unix.EEXIST, _, _) -> ());
     let write name bytes = Out_channel.with_open_bin (Filename.concat dir name) (fun oc -> Out_channel.output_string oc bytes) in
     write "serif.otf" Otf.dserif;
     write "italic.otf" Otf.ditalic;
     write "mono.otf" Otf.dmono;
     let conf = Filename.concat dir "fonts.conf" in
     write "fonts.conf"
       (Printf.sprintf
          "<?xml version=\"1.0\"?>\n<!DOCTYPE fontconfig SYSTEM \"fonts.dtd\">\n<fontconfig>\n  <include ignore_missing=\"yes\">/etc/fonts/fonts.conf</include>\n  <dir>%s</dir>\n  <cachedir>%s</cachedir>\n</fontconfig>\n"
          dir (Filename.concat dir "cache"));
     at_exit (fun () ->
         let rec rm p = if Sys.is_directory p then (Array.iter (fun f -> rm (Filename.concat p f)) (Sys.readdir p); Sys.rmdir p) else Sys.remove p in
         try rm dir with _ -> ());
     conf)

let run format source =
  let prog = executable () in
  match locate prog with
  | None -> raise (Missing (Printf.sprintf "graphviz dot not found (looked for %s); the .dot export works without it" prog))
  | Some exe ->
      let tmp = Filename.temp_file "lrdiag" ".dot" in
      Fun.protect
        ~finally:(fun () -> Sys.remove tmp)
        (fun () ->
          Out_channel.with_open_bin tmp (fun oc -> Out_channel.output_string oc source);
          let env = Array.append [| "FONTCONFIG_FILE=" ^ Lazy.force fontdir |] (Array.of_list (List.filter (fun v -> not (String.starts_with ~prefix:"FONTCONFIG_FILE=" v)) (Array.to_list (Unix.environment ())))) in
          let ic = Unix.open_process_args_full exe [| exe; "-T" ^ format; tmp |] env in
          let out_ch, _, err_ch = ic in
          set_binary_mode_in out_ch true;
          let out = In_channel.input_all out_ch in
          let _ = In_channel.input_all err_ch in
          match Unix.close_process_full ic with
          | Unix.WEXITED 0 -> out
          | _ -> raise (Missing (Printf.sprintf "%s -T%s failed" exe format)))

let svg source = run "svg" source

let pdf source = run "pdf" source

let inline svg =
  match String.index_opt svg '<' with
  | None -> svg
  | Some _ -> (
      let re = "<svg" in
      let n = String.length svg and m = String.length re in
      let rec find i = if i + m > n then None else if String.sub svg i m = re then Some i else find (i + 1) in
      match find 0 with Some i -> String.sub svg i (n - i) | None -> svg)
