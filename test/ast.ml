type value = String of string | Int of int | Bool of bool | Ref of string | List of value list

type item = Assign of string * value | Block of string * item list | Include of string

type config = item list
