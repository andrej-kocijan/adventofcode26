open Adventofcode26

type instruction_type =
  | At of { x : int; y : int }
  | Between of { left : string; right : string }
  | From of { x : int; y : int; from : string }

type instruction = { c : string; itype : instruction_type }

(* prints in the same format as the input lines *)
let show { c; itype } =
  match itype with
  | At a -> Printf.printf "%s is at %d,%d\n" c a.x a.y
  | Between b -> Printf.printf "%s is between %s and %s\n" c b.left b.right
  | From f -> Printf.printf "%s is %+d,%+d from %s\n" c f.x f.y f.from

let contains s sub =
  let n = String.length s and m = String.length sub in
  let rec go i = i + m <= n && (String.sub s i m = sub || go (i + 1)) in
  go 0

let parse_at s =
  let tokens = String.split_on_char ' ' s |> Array.of_list in
  let c = tokens.(0) in
  let coordinates =
    String.split_on_char ',' tokens.(3)
    |> List.map int_of_string |> Array.of_list
  in
  { c; itype = At { x = coordinates.(0); y = coordinates.(1) } }

let parse_between s =
  let tokens = String.split_on_char ' ' s |> Array.of_list in
  let c = tokens.(0) in
  let left = tokens.(3) in
  let right = tokens.(5) in
  { c; itype = Between { left; right } }

let parse_from s =
  let tokens = String.split_on_char ' ' s |> Array.of_list in
  let c = tokens.(0) in
  let from = tokens.(4) in
  let coordinates =
    String.split_on_char ',' tokens.(2)
    |> List.map int_of_string |> Array.of_list
  in
  { c; itype = From { x = coordinates.(0); y = coordinates.(1); from } }

let parse line =
  match line with
  | s when contains s "at" -> parse_at s
  | s when contains s "from" -> parse_from s
  | s when contains s "between" -> parse_between s
  | _ -> failwith "unknown instruction"

let avg a b = (a + b) / 2

let apply tbl inst =
  match inst.itype with
  | At a ->
      Hashtbl.replace tbl inst.c (a.x, a.y);
      true
  | Between b ->
      if not (Hashtbl.mem tbl b.left && Hashtbl.mem tbl b.right) then false
      else
        let xl, yl = Hashtbl.find tbl b.left in
        let xr, yr = Hashtbl.find tbl b.right in
        Hashtbl.replace tbl inst.c (avg xl xr, avg yl yr);
        true
  | From f ->
      if not (Hashtbl.mem tbl f.from) then false
      else
        let x, y = Hashtbl.find tbl f.from in
        Hashtbl.replace tbl inst.c (x + f.x, y + f.y);
        true

let find lines target =
  let tbl = Hashtbl.create (List.length lines) in
  let rec loop instructions =
    if not (Hashtbl.mem tbl target) then
      loop (List.filter (fun x -> not (apply tbl x)) instructions)
  in
  loop (List.map parse lines);
  let xs, ys = Hashtbl.find tbl target in
  Printf.printf "\n%d,%d\n" xs ys;
  ()

(* to_matrix *)
(* matrix_index_tbl *)
(* gaussian_elimination *)

let part1 lines =
  find lines "SHOVEL";
  0

let part2 lines = 0

let solve file =
  let lines = In_channel.with_open_text file In_channel.input_lines in
  Printf.printf "%s\n  Part 1: %d\n  Part 2: %d\n" file (part1 lines)
    (part2 lines)

(* every argument is an input file, e.g. the example and the real input *)
let () = Sys.argv |> Array.to_list |> List.tl |> List.iter solve
