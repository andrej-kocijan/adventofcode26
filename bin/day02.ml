let order = "roygbv"

let program lines =
  match lines with
  | program :: _ -> String.to_seq program |> List.of_seq
  | [] -> Seq.empty |> List.of_seq

let available lines =
  let tbl = Hashtbl.create 6 in
  program lines
  |> List.iter (fun x ->
      let n = Hashtbl.find_opt tbl x |> Option.value ~default:0 in
      Hashtbl.replace tbl x (n + 1));
  tbl

let rec update inp pos moves =
  pos := (!pos + 1) mod String.length order;
  incr moves;
  while order.[!pos] <> inp do
    pos := (!pos + 1) mod String.length order;
    incr moves
  done

let newProg lines =
  let tbl = available lines in
  let n = String.length order in
  let count c = Hashtbl.find_opt tbl c |> Option.value ~default:0 in

  let rec next pos =
    if count order.[pos] > 0 then pos else next ((pos - 1 + n) mod n)
  in

  let rec build pos remaining prog =
    if remaining = 0 then List.rev prog
    else
      let pos = next pos in
      Hashtbl.replace tbl order.[pos] (count order.[pos] - 1);
      build pos (remaining - 1) (order.[pos] :: prog)
  in
  build 0 (List.length (program lines)) []

let part1 lines =
  let pos = ref 0 in
  let moves = ref 0 in
  program lines |> List.iter (fun el -> update el pos moves);
  !moves

let part2 lines =
  let pos = ref 0 in
  let moves = ref 0 in
  newProg lines |> List.iter (fun el -> update el pos moves);
  !moves

let solve file =
  let lines = In_channel.with_open_text file In_channel.input_lines in
  Printf.printf "%s\n  Part 1: %d\n  Part 2: %d\n" file (part1 lines)
    (part2 lines)

(* every argument is an input file, e.g. the example and the real input *)
let () = Sys.argv |> Array.to_list |> List.tl |> List.iter solve
