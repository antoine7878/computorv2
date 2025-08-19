type polynome

val parse : Value.t list -> polynome Option.t
val get_roots : polynome -> (Value.t * Value.t * Value.t * string) Option.t
val sol_to_string : Value.t * Value.t * Value.t * string -> string Option.t
