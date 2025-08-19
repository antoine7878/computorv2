type t = { re : float; im : float; ex : int; nm : string }

let ( >>= ) = Option.bind

let () =
  Printexc.register_printer (function
    | Division_by_zero -> Some "Division by zero"
    | _ -> None)

let round_r f =
  let r = Float.round f in
  if f -. r < Float.epsilon && f -. r > -.Float.epsilon then r else f

let init re im ex nm = { re = round_r re; im = round_r im; ex; nm }
let initRe re = init re 0. 0 ""
let initI () = init 0. 1. 0 ""
let zero = init 0. 0. 0 ""
let one = init 1. 0. 0 ""
let set_nm nm v = init v.re v.im v.ex nm
let re v = v.re
let im v = v.im
let ex v = v.ex
let nm v = v.nm
let is_int v = Utils.is_int v.re && v.im = 0. && v.ex = 0 && v.nm = ""
let is_name v = (v.re = 1. || v.re = -1.) && v.im = 0. && v.ex = 1
let is_unknown v = v.ex <> 0 && v.nm <> ""
let is_val v = v.nm = "" || v.ex = 0
let is_zero v = v.re = 0. && v.im = 0.
let is_one v = v.re = 1. && v.im = 0. && (v.ex = 0 || v.nm = "")
let is_even v = is_int v && int_of_float v.re mod 2 = 0
let is_odd v = is_int v && int_of_float v.re mod 2 = 1
let is_neg v = v.re <= 0. && v.im <= 0.

let to_string v =
  let string_of_float f =
    if Utils.is_int f then string_of_int (int_of_float f) else string_of_float f
  in
  let string_of_pars v si = if v.re <> 0. && v.im <> 0. then si else "" in
  let string_of_sign v =
    if (v.re <> 0. && v.im <> 0.) || v.im < 0. then
      if v.im < 0. then "-" else "+"
    else ""
  in
  let string_of_re = function
    | 0. -> ""
    | n -> string_of_float n
  in
  let string_of_im n =
    let n = abs_float n in
    match n with
    | 0. -> ""
    | 1. -> "i"
    | n -> string_of_float n ^ "i"
  in
  let is_mult v = if v.re = 0. && v.im <> 0. && v.ex > 1 then "*" else "" in
  let string_of_ex ex unknown =
    match ex with
    | 0 -> ""
    | 1 -> unknown
    | n -> unknown ^ "^" ^ string_of_int n
  in
  match (v.re, v.im, v.ex) with
  | 0., 0., _ -> "0"
  | 1., 0., 0 -> "1"
  | 1., 0., _ -> string_of_ex v.ex v.nm
  | -1., 0., 0 -> "-1" ^ string_of_ex v.ex v.nm
  | -1., 0., _ -> "-" ^ string_of_ex v.ex v.nm
  | 0., 1., _ -> "i" ^ string_of_ex v.ex v.nm
  | 0., -1., _ -> "-i" ^ string_of_ex v.ex v.nm
  | _ ->
      string_of_pars v "("
      ^ string_of_re v.re
      ^ string_of_sign v
      ^ string_of_im v.im
      ^ string_of_pars v ")"
      ^ is_mult v
      ^ string_of_ex v.ex v.nm

let equ n1 n2 = n1.re = n2.re && n1.im = n2.im && n1.ex = n2.ex && n1.nm = n2.nm
let compare n1 n2 = compare (n2.nm, n1.ex) (n1.nm, n2.ex)

let add n1 n2 =
  if is_zero n1 then Some n2
  else if is_zero n2 then Some n1
  else if n1.ex = n2.ex && n1.nm = n2.nm then
    Some (init (n1.re +. n2.re) (n1.im +. n2.im) n1.ex n1.nm)
  else None

let sub n1 n2 =
  if is_zero n2 then Some n1
  else if is_zero n1 then Some (init (-.n2.re) (-.n2.im) n2.ex n2.nm)
  else if n1.ex = n2.ex && n1.nm = n2.nm then
    Some (init (n1.re -. n2.re) (n1.im -. n2.im) n1.ex n1.nm)
  else None

let multiply n1 n2 =
  if is_one n1 then Some n2
  else if is_one n2 then Some n1
  else if is_zero n1 || is_zero n2 then Some zero
  else if n1.nm = n2.nm || n1.nm = "" || n2.nm = "" then
    Some
      (init
         ((n1.re *. n2.re) -. (n1.im *. n2.im))
         ((n1.re *. n2.im) +. (n1.im *. n2.re))
         (n1.ex + n2.ex)
         (if n1.nm = "" then n2.nm else n1.nm))
  else None

let divide n1 n2 =
  if n2.re = 0. && n2.im = 0. then raise Division_by_zero
  else if n1.nm = n2.nm || n1.nm = "" || n2.nm = "" then
    let deno = (n2.re *. n2.re) +. (n2.im *. n2.im) in
    Some
      (init
         (((n1.re *. n2.re) +. (n1.im *. n2.im)) /. deno)
         (((n2.re *. n1.im) -. (n1.re *. n2.im)) /. deno)
         (n1.ex - n2.ex)
         (if n1.nm = "" then n2.nm else n1.nm))
  else None

let is_int n = Utils.is_int n.re && n.im = 0. && n.ex = 0

let power (n1 : t) (n2 : t) =
  let rec loop (n1 : t) (n : int) =
    match n with
    | 0 -> Some (init 1. 0. 0 n1.nm)
    | n when n > 0 -> loop n1 (n - 1) >>= multiply n1
    | n -> loop n1 (n + 1) >>= fun x -> divide x n1
  in
  if is_zero n2 then Some one
  else if is_zero n1 then Some zero
  else if is_one n1 then Some one
  else if is_one n2 then Some n1
  else if is_int n2 then loop n1 (int_of_float n2.re)
  else None

let modulo n1 n2 =
  if is_int n2 && Utils.is_int n1.re && n1.im = 0. && n1.ex = 0 then
    Some
      (init
         (float_of_int (int_of_float n1.re mod int_of_float n2.re))
         0. 0 n1.nm)
  else None

let negate v = init (-.v.re) (-.v.im) v.ex v.nm
let invert v = divide one v
let check v = v.ex = 0

let sin v =
  if check v then
    Some
      (init
         (Float.sin v.re *. Float.cosh v.im)
         (Float.cos v.re *. Float.sinh v.im)
         0 "")
  else None

let cos v =
  if check v then
    Some
      (init
         (Float.cos v.re *. Float.cosh v.im)
         (-.(Float.sin v.re *. Float.sinh v.im))
         0 v.nm)
  else None

let tan v =
  if check v then
    let deno = Float.cos (2. *. v.re) +. Float.cosh (2. *. v.im) in
    Some
      (init
         (Float.sin (2. *. v.re) /. deno)
         (Float.sinh (2. *. v.im) /. deno)
         0 "")
  else None

let exp v =
  if check v then
    Some (init (Float.exp v.re *. Float.cos v.im) (Float.sin v.im) 0 "")
  else None

let a v = Float.sqrt ((v.re *. v.re) +. (v.im *. v.im))
let abs v = if check v then Some (initRe (a v)) else None

let sqrt v =
  if check v then
    let sign v = if v.im > 0. then 1. else -1. in
    let abs = a v in
    let re = Float.sqrt ((abs +. v.re) /. 2.) in
    let im = sign v *. Float.sqrt ((abs -. v.re) /. 2.) in
    Some (init re im 0 "")
  else None

let has_dup lst =
  let res =
    List.fold_left
      (fun acc x ->
        if x.ex = 0 || x.nm = "" || List.exists (fun y -> y = x.nm) acc then acc
        else x.nm :: acc)
      [] lst
  in
  if List.length res < 2 then Some lst else None
