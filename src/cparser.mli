type t

type res =
  | Assignation of string * Node.t
  | AssignationFun of string * Node.t * Node.t
  | Evaluation of Node.t
  | Resolution of Node.t * Node.t
  | Command of string

val parse_number : t -> t * Node.t
val parse_name : t -> t * Node.t
val parse_operator : t -> t * string
val parse_function : t -> Node.t -> t * Node.t
val parse_expr : t -> t * Node.t
val parse : string -> Node.t
val build : string -> res
