let append a current = (10 * current) + a
let mul a current = current * a
let div a current = current / a
let bksp current = current / 10
let octal current = int_of_string (Printf.sprintf "%o" current)
let int_of_ch c = Char.code c - Char.code '0'

let replace a b current =
  string_of_int current
  |> String.map (fun x -> if x = a then b else x)
  |> int_of_string

let cmd_to_fun cmd =
  match String.sub cmd 1 (String.length cmd - 2) with
  | "oct" -> octal
  | "bksp" -> bksp
  | s when s.[0] = '*' -> mul (int_of_ch s.[1])
  | s when s.[0] = '/' -> div (int_of_ch s.[1])
  | s when String.length s = 4 -> replace s.[0] s.[3]
  | s -> append (int_of_string s)

let try_all commands tbl =
  let rec try_all_r current cmd =
    let next = cmd current in
    if next <= 9999 && not (Hashtbl.mem tbl next) then (
      Hashtbl.replace tbl next ();
      List.iter (fun cmd2 -> try_all_r next cmd2) commands)
  in
  try_all_r

let try3 commands tbl =
  let rec try3_r depth current cmd =
    let next = cmd current in
    Hashtbl.replace tbl next ();
    if depth < 2 && next <> current then
      List.iter (fun cmd2 -> try3_r (depth + 1) next cmd2) commands
  in
  try3_r 0

let collect lines try_f =
  let tbl = Hashtbl.create 1024 in
  let commands =
    lines |> List.hd |> String.split_on_char ' ' |> List.map cmd_to_fun
  in
  let f = try_f commands tbl 0 in
  List.iter f commands;
  tbl |> Hashtbl.to_seq_keys |> Seq.fold_left ( + ) 0

let part1 lines = collect lines try3
let part2 lines = collect lines try_all

let solve file =
  let lines = In_channel.with_open_text file In_channel.input_lines in
  Printf.printf "%s\n  Part 1: %d\n  Part 2: %d\n" file (part1 lines)
    (part2 lines)

(* every argument is an input file, e.g. the example and the real input *)
let () = Sys.argv |> Array.to_list |> List.tl |> List.iter solve
