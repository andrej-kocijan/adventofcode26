open Adventofcode26

module IntIntSet = Set.Make (struct
  type t = int * int

  let compare = compare
end)

let line_to_nums line =
  let two = String.split_on_char '-' line |> Array.of_list in
  let node = int_of_string two.(0) in
  let rest =
    two.(1) |> String.split_on_char ',' |> List.map (fun x -> int_of_string x)
  in
  (node, rest)

let max_id lines =
  lines |> List.map line_to_nums
  |> List.map (fun (node, rest) -> node :: rest)
  |> List.flatten |> List.fold_left max min_int

let to_adj_mat lines =
  let dim = max_id lines + 1 in
  let tbl = Hashtbl.create dim in
  let mat = Array.init_matrix dim dim (fun _ _ -> false) in
  lines |> List.map line_to_nums
  |> List.iter (fun (node, rest) ->
      List.iter
        (fun x ->
          mat.(node).(x) <- true;
          mat.(x).(node) <- true;
          Hashtbl.incr tbl x;
          Hashtbl.incr tbl node)
        rest);
  (mat, tbl)

let to_adj_list lines =
  let dim = max_id lines + 1 in
  let lst = Array.init dim (fun _ -> []) in
  lines |> List.map line_to_nums
  |> List.iter (fun (node, rest) ->
      List.iter
        (fun x ->
          lst.(node) <- x :: lst.(node);
          lst.(x) <- node :: lst.(x))
        rest);
  lst

let bfs from lines =
  let dim = max_id lines + 1 in
  let lst = to_adj_list lines in
  let distances = Array.init dim (fun _ -> -1) in
  let q = Queue.create () in
  Queue.add (from, 0) q;
  distances.(from) <- 0;
  while not (Queue.is_empty q) do
    let curr, dist = Queue.pop q in
    List.iter
      (fun n ->
        if distances.(n) = -1 then (
          distances.(n) <- dist + 1;
          Queue.add (n, dist + 1) q))
      lst.(curr)
  done;
  distances

let removals lines =
  let mat, tbl = to_adj_mat lines in
  while Hashtbl.length tbl > 4 do
    tbl |> Hashtbl.to_seq |> List.of_seq
    |> List.filter (fun (_, v) -> v < 3)
    |> List.iter (fun (k, _) ->
        Hashtbl.remove tbl k;
        Array.fill mat.(k) 0 (Array.length mat.(k)) false;
        Array.iteri
          (fun i row ->
            if row.(k) then Hashtbl.decr tbl i;
            row.(k) <- false)
          mat)
  done;
  tbl |> Hashtbl.to_seq_keys |> List.of_seq |> List.hd

let manhattan_ring x y d =
  Seq.init ((2 * d) + 1) (fun i -> i - d)
  |> Seq.flat_map (fun dx ->
      let r = d - abs dx in
      let a = x + dx in
      if r = 0 then Seq.return (a, y)
      else List.to_seq [ (a, y + r); (a, y - r) ])
  |> Seq.filter (fun (a, b) -> a >= 0 && b >= 0)
  |> IntIntSet.of_seq

let candidates x lines =
  let x1, y1 = (47, 30) in
  let x2, y2 = (29, 59) in
  let x3, y3 = (56, 35) in
  let d1 = (bfs 1 lines).(x) in
  let d2 = (bfs 2 lines).(x) in
  let d3 = (bfs 3 lines).(x) in
  let s1 = manhattan_ring x1 y1 d1 in
  let s2 = manhattan_ring x2 y2 d2 in
  let s3 = manhattan_ring x3 y3 d3 in
  IntIntSet.inter s1 (IntIntSet.inter s2 s3)
  |> IntIntSet.iter (fun (a, b) -> Printf.printf "(%d, %d), " a b)

let part1 lines = removals lines

let part2 lines =
  print_newline ();
  candidates 2026 lines;
  print_newline ();
  0

let solve file =
  let lines = In_channel.with_open_text file In_channel.input_lines in
  Printf.printf "%s\n  Part 1: %d\n  Part 2: %d\n" file (part1 lines)
    (part2 lines)

(* every argument is an input file, e.g. the example and the real input *)
let () = Sys.argv |> Array.to_list |> List.tl |> List.iter solve
