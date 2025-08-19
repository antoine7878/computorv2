type t = char list

type res =
  | Assignation of string * Node.t
  | AssignationFun of string * Node.t * Node.t
  | Evaluation of Node.t
  | Resolution of Node.t * Node.t
  | Command of string

exception Bad_input of t * string

let () =
  Printexc.register_printer (function
    | Bad_input (parser, msg) ->
        let c = try String.make 1 (List.hd parser) with _ -> "end" in
        Some (Printf.sprintf "Error: %s at `%s'" msg c)
    | _ -> None)

let of_string s =
  List.init (String.length s) (String.get s) |> List.map Char.lowercase_ascii

let to_string parser = String.of_seq (List.to_seq parser)

let rec skip_whitespace parser =
  match parser with
  | h :: t when Utils.is_space h -> skip_whitespace t
  | _ -> parser

let error parser msg = raise (Bad_input (parser, msg))

let check_matrix_shape mat =
  match mat with
  | [ [] ] -> true
  | h :: t ->
      let len = List.length h in
      List.exists (fun x -> len <> List.length x) t |> not
  | _ -> false

let parse_number parser =
  let rec to_decimal n = if n >= 1. then to_decimal (n /. 10.) else n in
  let rec parse_int parser num =
    match parser with
    | h :: t when Utils.is_digit h ->
        parse_int t ((num *. 10.) +. Utils.float_of_char h)
    | p -> (p, num)
  in
  let parser = skip_whitespace parser in
  let parser, n =
    match parser with
    | '-' :: t -> parse_int t 0. |> fun (p, n) -> (p, -.n)
    | '+' :: t | t -> parse_int t 0.
  in
  match parser with
  | '.' :: t ->
      let parser, dec_part = parse_int t 0. in
      (parser, Node.initRe (n +. to_decimal dec_part))
  | _ -> (parser, Node.initRe n)

let parse_name parser =
  let rec loop parser =
    match parser with
    | h :: t when Utils.is_alpha h ->
        let parser, n = loop t in
        (parser, h :: n)
    | p -> (p, [])
  in
  let parser, name = loop parser in
  match to_string name with
  | "i" -> (parser, Node.initI ())
  | name -> (parser, Node.initName name)

let parse_operator parser =
  match parser with
  | '*' :: '*' :: t -> (t, "**")
  | '*' :: t -> (t, "*")
  | h :: t -> (t, String.make 1 h)
  | p -> error p "parsing operator"

let rec get_operator l_node ops r_node =
  let make_op l os r =
    match os with
    | "-" -> Node.Operation (l, Operator.Addition, EvalNode.make_neg r)
    | "/" -> Node.Operation (l, Operator.Multiplication, EvalNode.make_inv r)
    | _ -> Node.Operation (l, Operator.of_string os, r)
  in
  match r_node with
  | Node.Operation (l, o, r) when o = Operator.Power && ops = "^" ->
      make_op l_node ops r_node
  | Node.Operation (l, o, r)
    when Operator.compare o (Operator.of_string ops) <= 0 ->
      make_op (get_operator l_node ops l) (Operator.to_string o) r
  | _ -> make_op l_node ops r_node

let rec parse_function parser name_node =
  match name_node with
  | Node.Neg (Node.Value v) when Value.is_name v -> (
      let name = Value.nm v in
      let p, e = parse_expr parser in
      match p with
      | h :: t when h = ')' -> (t, Node.Neg (Node.Function (name, e)))
      | _ -> error parser "parsing function")
  | Node.Value v when Value.is_name v -> (
      let name = Value.nm v in
      let p, e = parse_expr parser in
      match p with
      | h :: t when h = ')' -> (t, Node.Function (name, e))
      | _ -> error parser "parsing function")
  | _ -> error parser "parsing function name"

and parse_block parser =
  let p, e = parse_expr parser in
  match p with
  | h :: t when h = ')' -> (t, Node.Block e)
  | _ -> error parser "parsing block"

and parse_matrix_line (parser : t) : t * Node.t list =
  let rec loop parser =
    let parser = skip_whitespace parser in
    match parser with
    | ']' :: t | '[' :: ']' :: t -> (t, [])
    | ',' :: h :: t | '[' :: h :: t ->
        let parser, number = parse_expr (h :: t) in
        let parser = skip_whitespace parser in
        let parser, lst = loop parser in
        (parser, number :: lst)
    | _ -> error parser "parsing matrix line"
  in
  match parser with
  | ';' :: t | '[' :: t -> loop t
  | _ -> error parser "parsing matrix line"

and parse_matrix parser =
  let parser = skip_whitespace parser in
  let rec loop parser =
    match parser with
    | ']' :: t -> (t, [])
    | ';' :: t | '[' :: t ->
        let parser, line = parse_matrix_line parser in
        let parser = skip_whitespace parser in
        let parser, lstlst = loop parser in
        (parser, line :: lstlst)
    | _ -> error parser "parsing matrix"
  in
  let parser, lstlst =
    match parser with
    | '[' :: '[' :: ']' :: ']' :: t -> (t, [ [] ])
    | '[' :: t -> loop parser
    | _ -> error parser "parsing matrix"
  in
  if check_matrix_shape lstlst then (parser, Node.Matrix lstlst)
  else error parser "bad matrix shape"

and parse_expr parser =
  let rec parse_symbol parser =
    let parser = skip_whitespace parser in
    match parser with
    | '-' :: t -> parse_symbol t |> fun (p, n) -> (p, Node.Neg n)
    | '+' :: t -> parse_symbol t
    | '(' :: t -> parse_block t
    | '[' :: _ -> parse_matrix parser
    | h :: _ when Utils.is_digit h -> parse_number parser
    | h :: _ when Utils.is_alpha h -> parse_name parser
    | _ -> error parser "symbol of name"
  in
  let parse_implicit_mult arg =
    let parser, l_node = arg in
    let parser = skip_whitespace parser in
    match parser with
    | h :: _ when Utils.is_alpha h ->
        let parser, r_node = parse_expr parser in
        (parser, get_operator l_node "*" r_node)
    | _ -> (parser, l_node)
  in
  let parse_function2 arg =
    let parser, l_node = arg in
    let parser = skip_whitespace parser in
    match parser with
    | [] -> (parser, l_node)
    | h :: t when h = '(' -> parse_function t l_node
    | _ -> (parser, l_node)
  in
  let parse_operation arg =
    let parser, l_node = arg in
    let parser = skip_whitespace parser in
    match parser with
    | [] -> (parser, l_node)
    | h :: _ when Utils.is_op h ->
        let parser, op = parse_operator parser in
        let parser, r_node = parse_expr parser in
        (parser, get_operator l_node op r_node)
    | _ -> (parser, l_node)
  in
  parser
  |> parse_symbol
  |> parse_implicit_mult
  |> parse_function2
  |> parse_operation

let parse line =
  let parser, ast = of_string line |> parse_expr in
  if List.length parser > 0 then error parser "parsing expr remaining tokens"
  else ast

let parse_assignation name =
  let parser, ast = of_string name |> parse_expr in
  if List.length parser > 0 then error parser "parsing name remaining tokens"
  else
    match ast with
    | Node.Function (_, e) when Node.isName e -> ast
    | Node.Value n when Value.is_name n -> ast
    | Node.Operation (_, Operator.Multiplication, e) -> e
    | _ -> error [] "assignation invalid name"

let rm_last_char str = String.sub str 0 (String.length str - 1) |> String.trim

let build line =
  match String.split_on_char '=' line |> List.map String.trim with
  | [ expr; qm ] when qm = "?" -> Evaluation (parse expr)
  | [ expr; qm ] when String.ends_with ~suffix:"?" qm ->
      Resolution (parse expr, parse (rm_last_char qm))
  | [ name; expr ] -> (
      match parse_assignation name with
      | Node.Value n when Value.is_name n -> Assignation (Value.nm n, parse expr)
      | Node.Function (fn, fa) -> AssignationFun (fn, fa, parse expr)
      | _ -> error [] "invalid function name")
  | [ s ] -> Command s
  | _ -> error [ '?' ] "split error"
