let alphabet = "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/"

let base64 s =
  let n = String.length s in
  let b = Buffer.create ((n + 2) / 3 * 4) in
  let byte i = if i < n then Char.code s.[i] else 0 in
  let rec go i =
    if i < n then begin
      let x = (byte i lsl 16) lor (byte (i + 1) lsl 8) lor byte (i + 2) in
      let chars = min 3 (n - i) + 1 in
      for k = 0 to 3 do
        if k < chars then Buffer.add_char b alphabet.[(x lsr (18 - (6 * k))) land 63] else Buffer.add_char b '='
      done;
      go (i + 3)
    end
  in
  go 0;
  Buffer.contents b

let () =
  let raw = Array.length Sys.argv > 1 && Sys.argv.(1) = "--raw" in
  for i = (if raw then 2 else 1) to Array.length Sys.argv - 1 do
    let f = Sys.argv.(i) in
    let name = List.hd (String.split_on_char '.' (Filename.basename f)) in
    let bytes = In_channel.with_open_bin f In_channel.input_all in
    Printf.printf "let %s = %S\n" name (if raw then bytes else base64 bytes)
  done
