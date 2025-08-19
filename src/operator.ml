type t =
  | Addition
  | Substraction
  | Multiplication
  | Division
  | Modulo
  | Power
  | MatMult

let priority = function
  | Addition -> 0
  | Substraction -> 0
  | Multiplication -> 1
  | Division -> 1
  | Modulo -> 3
  | Power -> 2
  | MatMult -> 1

let compare p1 p2 = priority p1 - priority p2

let of_string op =
  match String.trim op with
  | "+" -> Addition
  | "-" -> Substraction
  | "*" -> Multiplication
  | "/" -> Division
  | "**" -> MatMult
  | "^" -> Power
  | "%" -> Modulo
  | n ->
      print_endline n;
      invalid_arg "Invalid operator"

let to_string = function
  | Addition -> " + "
  | Substraction -> " - "
  | Multiplication -> " * "
  | Division -> " / "
  | MatMult -> " ** "
  | Power -> "^"
  | Modulo -> " % "
