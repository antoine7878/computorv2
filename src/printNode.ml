open Node

let rec matrix_to_string mat =
  let line_to_string line =
    let rec loop = function
      | h :: [] -> to_string h
      | h :: t -> to_string h ^ "," ^ loop t
      | _ -> ""
    in
    "[" ^ loop line ^ "]"
  in
  let rec loop = function
    | h :: [] -> line_to_string h
    | h :: t -> line_to_string h ^ ";" ^ loop t
    | _ -> ""
  in
  match mat with
  | [ [] ] -> "[[]]"
  | mat -> "[" ^ loop mat ^ "]"

and to_string node =
  let rec loop node =
    let side l op =
      match l with
      | Operation (_, o, _) when Operator.compare o op < 0 -> "(" ^ loop l ^ ")"
      | _ -> loop l
    in

    let add_to_sting l r =
      let l_str = side l Operator.Addition in
      let r_str = side r Operator.Addition in
      if String.starts_with ~prefix:"--" r_str then
        l_str ^ " + " ^ String.sub r_str 2 (String.length r_str - 2)
      else if String.starts_with ~prefix:"-" r_str then
        l_str ^ " - " ^ String.sub r_str 1 (String.length r_str - 1)
      else l_str ^ " + " ^ r_str
    in
    let mult_to_sting l r =
      let l_str = side l Operator.Multiplication in
      let r_str = side r Operator.Multiplication in
      if String.starts_with ~prefix:"1 / " r_str then
        l_str ^ " / " ^ String.sub r_str 4 (String.length r_str - 4)
      else l_str ^ " * " ^ r_str
    in

    let op_to_string l op r =
      (match l with
      | Operation (_, o, _) when Operator.compare o op < 0 -> "(" ^ loop l ^ ")"
      | _ -> loop l)
      ^ Operator.to_string op
      ^
      match r with
      | Operation (_, o, _) when Operator.compare op o > 0 -> "(" ^ loop r ^ ")"
      | _ -> loop r
    in
    match node with
    | Value v -> Value.to_string v
    | Matrix mat -> matrix_to_string mat
    | Function (s, e) -> s ^ "(" ^ loop e ^ ")"
    | Operation (l, Operator.Addition, r) -> add_to_sting l r
    | Operation (l, Operator.Multiplication, r) -> mult_to_sting l r
    | Operation (l, op, r) -> op_to_string l op r
    | Block v -> "(" ^ loop v ^ ")"
    | Neg v -> "-" ^ loop v
    | Inv v -> "1 / (" ^ loop v ^ ")"
  in

  let str = loop node in
  match node with
  | Value _
    when String.starts_with ~prefix:"(" str && String.ends_with ~suffix:")" str
    -> String.sub str 1 (String.length str - 2)
  | _ -> str

let colors =
  [|
    (* "\027[0;30m"; *)
    (* "\027[0;31m"; *)
    "\027[0;32m";
    "\027[0;33m";
    "\027[0;34m";
    "\027[0;35m";
    "\027[0;36m";
    "\027[0;37m";
  |]

let color_len = Array.length colors
let reset = "\027[0;0m"

let print node =
  let rec loop node level =
    let level = level + 1 in
    let print_string s =
      print_string (colors.(level mod color_len) ^ s ^ reset)
    in
    let print_w_indent s =
      print_string (String.make level ' ');
      print_string s;
      print_string "\n"
    in
    let rec print_list s op =
      match s with
      | [ h ] ->
          loop h level;
          print_w_indent "]"
      | h :: t ->
          loop h level;
          print_w_indent op;
          print_list t op
      | _ -> ()
    in
    match node with
    | Value _ ->
        print_string "Vl ";
        print_w_indent (to_string node)
    | Matrix mat ->
        print_string "Mx ";
        print_w_indent "[";
        List.iter (fun x -> print_list x ";") mat
    | Function (s, e) ->
        print_string "Fn ";
        print_w_indent (s ^ "(");
        loop e level;
        print_w_indent ")"
    | Operation (l, op, r) ->
        print_string "Op ";
        print_w_indent (Operator.to_string op);
        loop l level;
        loop r level
    | Neg v ->
        print_string "Ng ";
        print_w_indent "-";
        loop v level
    | Inv v ->
        print_string "In ";
        print_w_indent ("1 / (" ^ to_string v ^ ")")
    | Block v ->
        print_string "Bl ";
        print_w_indent "(";
        loop v level;
        print_w_indent ")"
  in
  loop node 0
