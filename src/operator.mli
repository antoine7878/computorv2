type t =
  | Addition
  | Substraction
  | Multiplication
  | Division
  | Modulo
  | Power
  | MatMult

val of_string : string -> t
val to_string : t -> string
val priority : t -> int
val compare : t -> t -> int
