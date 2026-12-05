type t = Yojson.Safe.t

let mem k : t -> t = function `Assoc l -> (try List.assoc k l with Not_found -> `Null) | _ -> `Null
let ( % ) j k = mem k j
let int : t -> int = function `Int i -> i | `Float f -> int_of_float f | `Intlit s -> int_of_string s | _ -> -1
let opt_int : t -> int option = function `Int i -> Some i | `Float f -> Some (int_of_float f) | _ -> None
let str : t -> string = function `String s -> s | _ -> ""
let opt_str : t -> string option = function `String s -> Some s | _ -> None
let list : t -> t list = function `List l -> l | _ -> []
let bool : t -> bool = function `Bool b -> b | _ -> false
let null : t -> bool = function `Null -> true | _ -> false
let nth j i = match j with `List l -> (try List.nth l i with _ -> `Null) | _ -> `Null
let strings j = List.map str (list j)
let ints j = Array.of_list (List.map int (list j))
let length j = List.length (list j)
let last j = match List.rev (list j) with x :: _ -> x | [] -> `Null
