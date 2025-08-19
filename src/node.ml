exception Bad_type of string

let () =
  Printexc.register_printer (function
    | Bad_type msg -> Some (Printf.sprintf "Type error: %s" msg)
    | _ -> None)

type t =
  | Value of Value.t
  | Matrix of t list list
  | Function of string * t
  | Operation of t * Operator.t * t
  | Block of t
  | Neg of t
  | Inv of t

let to_int = function
  | Value _ -> 0
  | Matrix _ -> -2
  | Function _ -> -3
  | Operation _ -> -4
  | Block _ -> -5
  | Neg _ -> -6
  | Inv _ -> -7

let name = function
  | Value _ -> "Value"
  | Matrix _ -> "Matrix"
  | Function _ -> "Function"
  | Operation _ -> "Operation"
  | Block _ -> "Block"
  | Neg _ -> "Neg"
  | Inv _ -> "Inv"

let isOf t node = name node = t

let is_zero = function
  | Value v -> Value.is_zero v
  | n -> false

let is_even = function
  | Value v -> Value.is_even v
  | _ -> false

let is_odd = function
  | Value v -> Value.is_odd v
  | _ -> false

let isName = function
  | Value v -> Value.is_name v
  | _ -> false

let value x = Value x
let initValue re im ex nm = value (Value.init re im ex nm)
let initRe re = initValue re 0. 0 ""
let initI () = initValue 0. 1. 0 ""
let initName name = initValue 1. 0. 1 name
let matrix lst = Matrix lst
let funct name arg = Function (name, arg)

let make_add l r =
  let o = Operator.Addition in
  match (l, r) with
  | Neg _, r -> Operation (r, o, l)
  | _ -> Operation (l, o, r)

let make_mult l r =
  let o = Operator.Multiplication in
  match (l, r) with
  | Inv _, l -> Operation (l, o, r)
  | _ -> Operation (l, o, r)

let make_sum lst =
  match lst with
  | [] -> Value Value.zero
  | h :: t -> List.fold_left (fun acc x -> make_add x acc) h t

let make_prod lst =
  match lst with
  | [] -> Value Value.one
  | h :: t -> List.fold_left (fun acc x -> make_mult x acc) h t

let operation l o r =
  match o with
  | Operator.Addition -> make_add l r
  | _ -> Operation (l, o, r)

let block n = Block n
let neg n = Neg n
let inv n = Inv n
let map_matrix fn mat = List.map (fun line -> List.map fn line) mat

let shape_matrix mat =
  match mat with
  | [] -> (0, 0)
  | h :: t -> (List.length mat, List.length h)

let op_term_matrix op m1 m2 =
  if shape_matrix m1 = shape_matrix m2 then
    Matrix
      (List.map2
         (fun l1 l2 -> List.map2 (fun n1 n2 -> operation n1 op n2) l1 l2)
         m1 m2)
  else raise (Bad_type "wrong matrix shapes")

let scalmult_matrix v m =
  Matrix (map_matrix (fun x -> operation (Value v) Operator.Multiplication x) m)

let rec transpose_matrix m =
  match m with
  | [] -> []
  | m when List.mem [] m -> []
  | m -> List.map List.hd m :: transpose_matrix (List.map List.tl m)

let dot_product l1 l2 =
  make_sum
    (List.map2 (fun n1 n2 -> operation n1 Operator.Multiplication n2) l1 l2)

let matmult_matrix m1 m2 =
  if snd (shape_matrix m1) = fst (shape_matrix m2) then
    Matrix
      (List.map
         (fun l1 ->
           List.map (fun l2 -> dot_product l2 l1) (transpose_matrix m2))
         m1)
  else raise (Bad_type "wrong matrix shapes")

let rec fold fn acc node =
  let acc = fn acc node in
  match node with
  | Operation (l, op, r) -> fold fn (fold fn acc l) r
  | Function (fname, arg) -> fold fn acc arg
  | Block n -> fold fn acc n
  | Inv n | Neg n -> fold fn acc n
  | Matrix mat ->
      List.fold_left (fun al l -> List.fold_left (fold fn) al l) acc mat
  | node -> fn acc node

let rec map fn node =
  fn
    (match node with
    | Operation (l, op, r) -> operation (map fn l) op (map fn r)
    | Function (fname, arg) -> Function (fname, map fn arg)
    | Block n -> Block (map fn n)
    | Neg n -> Neg (map fn n)
    | Inv n -> Inv (map fn n)
    | Matrix mat -> Matrix (map_matrix (map fn) mat)
    | node -> node)

let exists fn node = fold (fun acc x -> acc || fn x) false node
let all fn node = fold (fun acc x -> acc && fn x) true node

let replace_name old_name new_name node =
  let fn = function
    | Value v when Value.nm v = old_name ->
        initValue (Value.re v) (Value.im v) (Value.ex v) new_name
    | node -> node
  in
  map fn node

let rec equ n1 n2 =
  match (n1, n2) with
  | Function (fn1, arg1), Function (fn2, arg2) -> fn1 = fn2 && equ arg1 arg2
  | Value v1, Value v2 -> Value.equ v1 v2
  | Operation (l1, op1, r1), Operation (l2, op2, r2)
    when op1 = Operator.Addition || op1 = Operator.Multiplication ->
      op1 = op2 && ((equ l1 l2 && equ r1 r2) || (equ l1 r2 && equ r1 l2))
  | Operation (l1, op1, r1), Operation (l2, op2, r2) ->
      op1 = op2 && equ l1 l2 && equ r1 r2
  | Neg v1, Neg v2 | Inv v1, Inv v2 | Block v1, Block v2 -> equ v1 v2
  | Matrix m1, Matrix m2 ->
      List.for_all2 (fun a b -> List.for_all2 equ a b) m1 m2
  | _ -> false

let rec remove_blocks node =
  let fn = function
    | Block e -> remove_blocks e
    | node -> node
  in
  map fn node

let rec distrib node =
  let dist l r =
    match (l, r) with
    | n, Operation (l, Operator.Addition, r)
    | Operation (l, Operator.Addition, r), n ->
        Some (make_add (make_mult n l) (make_mult n r))
    | _ -> None
  in
  let loop = function
    | Operation (l, Operator.Multiplication, r) as n ->
        Option.value (dist l r) ~default:n
    | n -> n
  in
  match map loop node with
  | n when equ n node -> n
  | n -> distrib n
