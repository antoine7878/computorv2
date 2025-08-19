type env = (string, Node.t) Hashtbl.t
type predef = (string, Value.t -> Value.t Option.t) Hashtbl.t

exception Unknown_symbol of string
exception Invalid_set of string
exception Unknown_name of string
exception Unknown_function of string

let () =
  Printexc.register_printer (function
    | Unknown_symbol sym -> Some (Printf.sprintf "Unknown symbol: %s" sym)
    | Unknown_name sym -> Some (Printf.sprintf "Unknown name: %s" sym)
    | Unknown_function sym -> Some (Printf.sprintf "Unknown function: %s" sym)
    | Invalid_set sym -> Some (Printf.sprintf "Invalid assignation: %s" sym)
    | _ -> None)

(* --------------- PREDEF --------------- *)
(* --------------- PREDEF --------------- *)
(* --------------- PREDEF --------------- *)

let fns =
  [
    ("sin", Value.sin);
    ("cos", Value.cos);
    ("exp", Value.exp);
    ("sqrt", Value.sqrt);
    ("abs", Value.abs);
    ("tan", Value.tan);
  ]

let predef_values =
  [
    ("e", Float.exp 1.);
    ("pi", Float.pi);
    ("pi_t", Float.pi /. 2.);
    ("pi_f", Float.pi /. 4.);
    ("sqrt_t", Float.sqrt 2.);
  ]

let initPredef () =
  let predef_env = Hashtbl.create 1024 in
  List.iter (fun (name, fn) -> Hashtbl.add predef_env name fn) fns;
  predef_env

let predef_env = initPredef ()
let is_predef name = Option.is_some (Hashtbl.find_opt predef_env name)

let apply_function fn_name fn_arg =
  match fn_arg with
  | Node.Value v ->
      let ( >>= ) = Option.bind in
      Hashtbl.find_opt predef_env fn_name
      >>= (fun fn -> fn v)
      >>= (fun x -> Some (Node.Value x))
      |> Option.value ~default:(Node.Function (fn_name, fn_arg))
  | _ -> Node.Function (fn_name, fn_arg)

let rec calc_predef node =
  let fn = function
    | Node.Function (fn_name, fn_arg) ->
        apply_function fn_name (calc_predef fn_arg)
    | n -> n
  in
  Node.map fn node |> EvalNode.eval

(* --------------- ENV --------------- *)
(* --------------- ENV --------------- *)
(* --------------- ENV --------------- *)

let init () =
  let env = Hashtbl.create 1024 in
  List.iter
    (fun (name, value) -> Hashtbl.add env name (Node.initRe value) |> ignore)
    predef_values;
  env

let env = init ()

let clear () =
  Hashtbl.clear env;
  List.iter
    (fun (name, value) -> Hashtbl.add env name (Node.initRe value) |> ignore)
    predef_values

let rec to_string () =
  let fn k v acc =
    if
      Node.exists
        (function
          | Node.Value v -> Value.nm v = k
          | _ -> false)
        v
    then
      k
      ^ "(X) = "
      ^ (v |> Node.replace_name k "X" |> PrintNode.to_string)
      ^ "\n"
      ^ acc
    else k ^ " = " ^ PrintNode.to_string v ^ "\n" ^ acc
  in
  let s = Hashtbl.fold fn env "" in
  let len = String.length s in
  if len > 3 then String.sub s 0 (len - 1) else s

let get_opt_fun name =
  Option.bind (Hashtbl.find_opt env name) (fun x ->
      match x with
      | Node.Function (_, node) -> Some node
      | _ -> raise (Unknown_function name))

let get_opt_name name =
  Option.bind (Hashtbl.find_opt env name) (fun x ->
      match x with
      | Value _ | Matrix _ -> Some x
      | _ -> raise (Unknown_name name))

let set name f =
  match f with
  | Node.Value v when Value.nm v <> "" && Value.ex v <> 0 ->
      raise (Invalid_set name)
  | Node.Matrix _ | Node.Value _ ->
      Hashtbl.remove env name;
      Hashtbl.add env name f;
      f
  | Node.Function (_, n) ->
      Hashtbl.remove env name;
      Hashtbl.add env name f;
      n
  | _ -> raise (Invalid_set name)

let rec replace_env node =
  let new_branch value new_node =
    let re, im, ex = (Value.re value, Value.im value, Value.ex value) in
    Node.Operation
      ( Node.initValue re im 0 "",
        Operator.Multiplication,
        Node.Operation (new_node, Operator.Power, Node.initRe (float_of_int ex))
      )
  in
  let replace_name_with_node old_name new_node node =
    let fn = function
      | Node.Value v when Value.nm v = old_name -> new_branch v new_node
      | node -> node
    in
    Node.map fn node
  in
  let rec fn node =
    match node with
    | Node.Value v when Value.nm v <> "" -> (
        let name = Value.nm v in
        match get_opt_name name with
        | Some x -> new_branch v x
        | None -> node)
    | Node.Function (fn_name, fn_arg) -> (
        match get_opt_fun fn_name with
        | Some x when not (is_predef fn_name) ->
            replace_name_with_node "X" fn_arg x |> replace_env
        | _ -> node)
    | node -> node
  in
  Node.map fn node
