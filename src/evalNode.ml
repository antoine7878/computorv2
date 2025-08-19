open Node

let rec make_neg = function
  | Value v -> Value (Value.negate v)
  | Neg n -> n
  | Operation (l, op, r) when op = Operator.Addition ->
      operation (make_neg r) op (make_neg l)
  | Operation (l, op, r)
    when op = Operator.Multiplication || op = Operator.MatMult ->
      operation (make_neg l) op r
  | Operation (l, op, r) when op = Operator.Power && is_even r ->
      Operation (l, op, r)
  | Operation (l, op, r) when op = Operator.Power && is_odd r ->
      Operation (make_neg l, op, r)
  | node -> Neg node

let rec make_inv = function
  | n when is_zero n -> raise Division_by_zero
  | Node.Value v -> Value (Option.value (Value.invert v) ~default:v)
  | Node.Inv n -> n
  | Node.Operation (l, op, r) when op = Operator.Multiplication ->
      Node.Operation (make_inv l, op, make_inv r)
  | Node.Operation (l, op, r) when op = Operator.Power ->
      Node.Operation (l, op, make_neg r)
  | Node.Block t -> make_inv t
  | Node.Neg t -> make_inv t
  | n -> Node.Inv n

and power_node l r =
  match (l, r) with
  | l, Value v when is_zero l && Value.re v < 0. -> raise Division_by_zero
  | Operation (x, op, y), r when op = Operator.Power ->
      Some (operation x op (operation y Operator.Multiplication r))
  | Value l, Value r -> Option.map value (Value.power l r)
  | Value v, n when Value.is_zero v -> Some (Value Value.zero)
  | Value v, n when Value.is_one v -> Some (Value Value.one)
  | n, Value v when Value.is_zero v -> Some (Value Value.one)
  | n, Value v when Value.is_one v -> Some n
  | _, _ -> None

let do_the_rec n lo ro op_node op make_oposite =
  let fn a b = Some (operation a op (make_oposite b)) in
  match op_node n lo with
  | Some x -> fn x ro
  | None -> (
      match op_node n ro with
      | Some x -> fn x lo
      | None -> None)

let rec add_node l r =
  match (l, r) with
  | Matrix m1, Matrix m2 -> Some (op_term_matrix Operator.Addition m1 m2)
  | (Matrix _, Value v | Value v, Matrix _) when Value.is_unknown v -> None
  | Matrix m, o | o, Matrix m -> raise (Bad_type "cannot add matrix and scalar")
  | Value l, Value r -> Option.map value (Value.add l r)
  | l, Neg r -> sub_node l r
  | Neg l, r -> sub_node r l
  | Value v, n when Value.is_zero v -> Some n
  | n, Value v when Value.is_zero v -> Some n
  | n, Operation (lo, op, ro) when op = Operator.Addition ->
      do_the_rec n lo ro add_node op (fun x -> x)
  | Operation (lo, op, ro), n when op = Operator.Addition ->
      do_the_rec n lo ro add_node op (fun x -> x)
  | l, r when equ l r ->
      Some (operation l Operator.Multiplication (initValue 2. 0. 0 ""))
  | _, _ -> None

and sub_node l r =
  match (l, r) with
  | Matrix m1, Matrix m2 -> Some (op_term_matrix Operator.Substraction m1 m2)
  | (Matrix _, Value v | Value v, Matrix _) when Value.is_unknown v -> None
  | Matrix m, o | o, Matrix m ->
      raise (Bad_type "cannot substract matrix and scalar")
  | Value l, Value r -> Option.map value (Value.sub l r)
  | Value v, n when Value.is_zero v -> Some (make_neg n)
  | n, Value v when Value.is_zero v -> Some n
  | n, Operation (lo, op, ro) when op = Operator.Addition ->
      do_the_rec n lo ro sub_node op make_neg
  | Operation (lo, op, ro), n when op = Operator.Addition ->
      do_the_rec n lo ro sub_node op (fun x -> x)
  | l, r when equ l r -> Some (Value Value.zero)
  | _, _ -> None

and mult_node l r =
  match (l, r) with
  | Matrix m, Value v | Value v, Matrix m -> Some (scalmult_matrix v m)
  | Matrix m1, Matrix m2 -> Some (op_term_matrix Operator.Multiplication m1 m2)
  | Value l, Value r -> Option.map value (Value.multiply l r)
  | l, Inv r -> div_node l r
  | Inv l, r -> div_node r l
  | (Value v, n | n, Value v) when Value.is_zero v -> Some (Value Value.zero)
  | (Value v, n | n, Value v) when Value.is_one v -> Some n
  | n, Operation (lo, op, ro) when op = Operator.Multiplication ->
      do_the_rec n lo ro mult_node op (fun x -> x)
  | Operation (lo, op, ro), n when op = Operator.Multiplication ->
      do_the_rec n lo ro mult_node op (fun x -> x)
  | l, r when equ l r ->
      Some (operation l Operator.Power (initValue 2. 0. 0 ""))
  | _, _ -> None

and div_node l r =
  match (l, r) with
  | Value l, Value r -> Option.map value (Value.divide l r)
  | l, Inv r -> mult_node l r
  | Inv l, r -> Option.bind (mult_node l r) (fun x -> Some (make_inv x))
  | Neg (Value v), n when Value.is_one v -> Some n
  | n, Value v when Value.is_one v -> Some n
  | n, Operation (lo, op, ro) when op = Operator.Multiplication ->
      do_the_rec n lo ro div_node op inv
  | Operation (lo, op, ro), n when op = Operator.Multiplication ->
      do_the_rec n lo ro div_node op (fun x -> x)
  | l, r when equ l r -> Some (Value Value.one)
  | _, _ -> None

let modulo_node l r =
  match (l, r) with
  | Value l, Value r -> Option.map value (Value.modulo l r)
  | _, _ -> None

let matmult_node l r =
  match (l, r) with
  | Matrix m1, Matrix m2 -> Some (matmult_matrix m1 m2)
  | _, _ -> None

let fn_of_op op =
  match op with
  | Operator.Addition -> add_node
  | Operator.Multiplication -> mult_node
  | Operator.Modulo -> modulo_node
  | Operator.Power -> power_node
  | Operator.MatMult -> matmult_node
  | _ -> failwith "wrong Operator"

let rec do_op_lst lst op make_res flatten v =
  let rec loop = function
    | h :: m :: t -> (
        match (fn_of_op op) h m with
        | None -> h :: loop (m :: t)
        | Some res -> loop (res :: t))
    | l -> l
  in
  match loop lst with
  | [ h ] -> h
  | [] -> v
  | s -> make_res (flatten s)

let do_op l op r =
  match (fn_of_op op) l r with
  | None when op = Operator.Addition -> make_add l r
  | None -> operation l op r
  | Some x -> x

let rec eval node =
  let rec loop node =
    match node with
    | Value _ -> node
    | Operation (l, op, r) -> do_op (loop l) op (loop r)
    | Neg n -> make_neg (loop n)
    | Inv n -> make_inv (loop n)
    | Function (f_name, f_arg) -> Function (f_name, loop f_arg)
    | Block n -> Block (loop n)
    | Matrix mat -> Matrix (List.map (fun line -> List.map loop line) mat)
  in
  match loop node with
  | n when equ n node -> n
  | n -> eval n
