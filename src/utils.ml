let is_int x = Float.round x = x
let is_digit c = c >= '0' && c <= '9'
let is_space c = c = ' ' || c = '\t' || c = '\n'
let is_alpha c = (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || c = '_'
let is_op c = c = '+' || c = '-' || c = '*' || c = '/' || c = '%' || c = '^'
let float_of_char c = float_of_int (Char.code c - Char.code '0')

let exec prog argv =
  match Unix.fork () with
  | -1 -> failwith "forkfailed"
  | 0 -> Unix.execvp prog argv
  | pid ->
      Unix.wait () |> ignore;
      ""
