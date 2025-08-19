type polynome = { a : Value.t; b : Value.t; c : Value.t; nm : string }
(* a*nm^2 + b*nm + c *)

let zero = { a = Value.zero; b = Value.zero; c = Value.zero; nm = "" }

let print p =
  Printf.printf "%s%s^2 + %s%s + %s = 0\n" (Value.to_string p.a) p.nm
    (Value.to_string p.b) p.nm (Value.to_string p.c)

let ( ++ ) a b = Value.add a b |> Option.get
let ( -- ) a b = Value.sub a b |> Option.get
let ( ** ) a b = Value.multiply a b |> Option.get
let ( // ) a b = Value.divide a b |> Option.get

let add x y =
  Some
    {
      a = x.a ++ y.a;
      b = x.b ++ y.b;
      c = x.c ++ y.c;
      nm = (if y.nm = "" then x.nm else y.nm);
    }

let ( >>= ) = Option.bind
let sort_monones p = Some (List.sort Value.compare p)

let get_monome v =
  let gve v = Value.init (Value.re v) (Value.im v) 0 "" in
  match Value.ex v with
  | 0 -> Some { a = Value.zero; b = Value.zero; c = gve v; nm = Value.nm v }
  | 1 -> Some { a = Value.zero; b = gve v; c = Value.zero; nm = Value.nm v }
  | 2 -> Some { a = gve v; b = Value.zero; c = Value.zero; nm = Value.nm v }
  | _ -> None

let rec parse_polynome = function
  | [] -> Some zero
  | h :: t ->
      get_monome h >>= fun x ->
      parse_polynome t >>= fun y -> add x y

let roots_deg_2 (p : polynome) =
  let delta = (p.b ** p.b) -- (Value.initRe 4. ** p.a ** p.c) in
  let r = Value.sqrt delta |> Option.get in
  Some
    ( (Value.negate p.b -- r) // (Value.initRe 2. ** p.a),
      (Value.negate p.b ++ r) // (Value.initRe 2. ** p.a),
      p.a,
      p.nm )

let roots_deg_1 p =
  Some (Value.negate p.c // p.b, Value.negate p.c // p.b, p.a, p.nm)

let get_roots p =
  if Value.is_zero p.a && Value.is_zero p.b then None
  else if Value.is_zero p.a then roots_deg_1 p
  else roots_deg_2 p

let sol_to_string (r1, r2, _, nm) =
  let r1 = Value.to_string r1 in
  let r2 = Value.to_string r2 in
  if r1 = r2 then Some (Printf.sprintf "%s0 = %s" nm r1)
  else Some (Printf.sprintf "%s1 = %s, %s2 = %s" nm r1 nm r2)

let parse values = Some values >>= sort_monones >>= parse_polynome
