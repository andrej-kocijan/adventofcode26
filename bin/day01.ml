let count_table lines =
  let tbl = Hashtbl.create (List.length lines) in
  List.iter
    (fun x ->
      match Hashtbl.find_opt tbl x with
      | Some s -> Hashtbl.replace tbl x (s + 1)
      | None -> Hashtbl.add tbl x 1)
    lines;
  (* Could be:
      let n = Hashtbl.find_opt tbl x |> Option.value ~default:0 in
      Hashtbl.replace tbl x (n + 1)) *)
  tbl

let prod_top_3 lines cmp =
  count_table lines |> Hashtbl.to_seq |> List.of_seq
  |> List.sort (fun (_, a) (_, b) -> cmp a b)
  |> List.take 3 (* == |> List.filteri (fun i _ -> i < 3) *)
  |> List.map (fun (k, _) -> int_of_string k)
  |> List.fold_left ( * ) 1

let part1 lines = prod_top_3 lines (Fun.flip compare)
let part2 lines = prod_top_3 lines compare

let solve file =
  let lines = In_channel.with_open_text file In_channel.input_lines in
  Printf.printf "%s\n  Part 1: %d\n  Part 2: %d\n" file (part1 lines)
    (part2 lines)

(* every argument is an input file, e.g. the example and the real input *)
let () = Sys.argv |> Array.to_list |> List.tl |> List.iter solve
