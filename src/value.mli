type t

val zero : t
val one : t
val re : t -> float
val im : t -> float
val ex : t -> int
val nm : t -> string
val to_string : t -> string
val init : float -> float -> int -> string -> t
val initRe : float -> t
val initI : unit -> t
val set_nm : string -> t -> t
val is_name : t -> bool
val is_unknown : t -> bool
val equ : t -> t -> bool
val compare : t -> t -> int
val add : t -> t -> t Option.t
val sub : t -> t -> t Option.t
val multiply : t -> t -> t Option.t
val divide : t -> t -> t Option.t
val power : t -> t -> t Option.t
val modulo : t -> t -> t Option.t
val negate : t -> t
val invert : t -> t Option.t
val is_zero : t -> bool
val is_one : t -> bool
val is_even : t -> bool
val is_odd : t -> bool
val is_neg : t -> bool
val sin : t -> t Option.t
val cos : t -> t Option.t
val tan : t -> t Option.t
val exp : t -> t Option.t
val abs : t -> t Option.t
val sqrt : t -> t Option.t
val has_dup : t list -> t list Option.t
