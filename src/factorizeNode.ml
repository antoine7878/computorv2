open Node

let ( >>= ) = Option.bind

let make_fact x1 x2 a nm =
  let make_term x =
    if false then initName nm else make_add (initName nm) (Neg x)
  in
  make_prod [ a; make_term x1; make_term x2 ]

let fact_poly (x1, x2, a, nm) =
  match Value.is_zero a with
  | true -> None
  | false -> Some (make_fact (Value x1) (Value x2) (Value a) nm)

let to_value_list node =
  let rec loop = function
    | Operation (Value vl, Operator.Addition, Value vr) -> [ vl; vr ]
    | Operation (Value v, Operator.Addition, n)
    | Operation (n, Operator.Addition, Value v) -> v :: loop n
    | Operation (l, Operator.Addition, r) -> loop l @ loop r
    | _ -> []
  in
  loop node

let factorize node =
  let rec loop = function
    | Operation (_, Operator.Addition, _) as node ->
        node
        |> to_value_list
        |> Value.has_dup
        >>= Polynome.parse
        >>= Polynome.get_roots
        >>= fact_poly
        |> Option.value ~default:node
    | Function (fname, arg) -> funct fname (loop arg)
    | Operation (l, op, r) when op <> Operator.Addition ->
        operation (loop l) op (loop r)
    | Block n -> block (loop n)
    | Neg n -> neg (loop n)
    | Inv n -> inv (loop n)
    | n -> n
  in
  loop node |> EvalNode.eval
