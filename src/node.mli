type t =
  | Value of Value.t
  | Matrix of t list list
  | Function of string * t
  | Operation of t * Operator.t * t
  | Block of t
  | Neg of t
  | Inv of t

exception Bad_type of string

(* convert *)
val name : t -> string

(* constructors *)
val value : Value.t -> t
val funct : string -> t -> t
val operation : t -> Operator.t -> t -> t
val make_sum : t list -> t
val make_prod : t list -> t
val block : t -> t
val neg : t -> t
val inv : t -> t
val make_add : t -> t -> t
val make_mult : t -> t -> t

(* value *)
val initValue : float -> float -> int -> string -> t
val initRe : float -> t
val initI : unit -> t
val initName : string -> t
val initName : string -> t

(* is *)
val is_zero : t -> bool
val isOf : string -> t -> bool
val isName : t -> bool
val is_even : t -> bool
val is_odd : t -> bool
val equ : t -> t -> bool

(* op *)
val op_term_matrix : Operator.t -> t list list -> t list list -> t
val matmult_matrix : t list list -> t list list -> t
val scalmult_matrix : Value.t -> t list list -> t

(* interator *)
val map : (t -> t) -> t -> t
val fold : ('a -> t -> 'a) -> 'a -> t -> 'a
val exists : (t -> bool) -> t -> bool
val all : (t -> bool) -> t -> bool
val remove_blocks : t -> t
val replace_name : string -> string -> t -> t
val distrib : t -> t
