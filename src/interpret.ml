let print x =
  print_endline "&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&";
  PrintNode.print x;
  print_endline "&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&&";
  x

let print_prompt () = Printf.printf ">>> %!"

let exit_prog () =
  print_endline "exit";
  exit 0

let simplify node =
  node
  |> Node.remove_blocks
  |> Cenv.replace_env
  |> EvalNode.eval
  |> Cenv.calc_predef

let evaluation node =
  node
  |> simplify
  |> FactorizeNode.factorize
  |> EvalNode.eval
  |> Node.distrib
  |> EvalNode.eval
  |> PrintNode.to_string
  |> Option.some

let assignation_var name node =
  node
  |> simplify
  |> Cenv.set name
  |> PrintNode.to_string
  |> Option.some

let assignation_fun f_name f_arg node =
  let f_arg =
    if Node.isName f_arg then PrintNode.to_string f_arg
    else raise (Node.Bad_type "function assignation arguement must be a name")
  in
  node
  |> simplify
  |> Node.replace_name f_arg "X"
  |> (fun node -> Cenv.set f_name (Node.Function (f_name, node)))
  |> Node.replace_name "X" f_arg
  |> PrintNode.to_string
  |> Option.some

let resolution n1 n2 =
  let ( >>= ) = Option.bind in
  Node.Operation
    (simplify n1, Operator.Addition, simplify (EvalNode.make_neg n2))
  |> simplify
  |> simplify
  |> FactorizeNode.to_value_list
  |> Value.has_dup
  >>= Polynome.parse
  >>= Polynome.get_roots
  >>= Polynome.sol_to_string
  |> Option.value ~default:"cannot solve"
  |> Option.some

let run_cmd = function
  | "exit" -> Some (exit_prog ())
  | "env" -> Some (Cenv.to_string ())
  | "clear" ->
      Utils.exec "clear" [||] |> ignore;
      None
  | "" -> Some ""
  | s -> Some (s ^ ": command not found")

let run_line line is_print =
  let res =
    match Cparser.build line with
    | Cparser.Evaluation node -> evaluation node
    | Cparser.Assignation (name, node) -> assignation_var name node
    | Cparser.AssignationFun (f_name, f_arg, node) ->
        assignation_fun f_name f_arg node
    | Cparser.Resolution (n1, n2) -> resolution n1 n2
    | Cparser.Command cmd -> run_cmd cmd
  in
  match (is_print, res) with
  | true, Some res ->
      print_endline res;
      res
  | false, Some res -> res
  | _ -> ""

let run_eval_list exprs is_print =
  Cenv.clear ();
  try
    let fn line =
      if is_print then Printf.printf ">>> %s\n" line;
      run_line line is_print
    in
    List.fold_left (fun _ x -> fn x) "" exprs
  with e -> Printexc.to_string e

let rec run_eval_loop () =
  print_prompt ();
  match In_channel.input_line stdin with
  | Some line ->
      run_line line true |> ignore;
      run_eval_loop ()
  | None -> print_newline ()
