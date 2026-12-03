let is_square arr i j size =
  arr.(i).[j] = '#'
  && arr.(i + size).[j] = '#'
  && arr.(i).[j + size] = '#'
  && arr.(i + size).[j + size] = '#'

let is_square_rotated arr i j a b =
  arr.(i).[j] = '#'
  && arr.(i + a).[j + b] = '#'
  && arr.(i + a - b).[j + b + a] = '#'
  && arr.(i - b).[j + a] = '#'

(* yes, i am ashamed, this does the same: *)
(* let pair_seq arr i j = *)
(*   let n = Array.length arr and m = String.length arr.(i) in *)
(*   Seq.init (n - 1 - i) (fun a -> a + 1) *)
(*   |> Seq.flat_map (fun a -> Seq.init (i + 1) (fun b -> (a, b))) *)
(*   |> Seq.filter (fun (a, b) -> j + a + b < m) *)
let pair_seq arr i j =
  let n = Array.length arr in
  let m = String.length arr.(i) in
  let a_limit = n - i in
  let b_limit = m - j in
  Seq.product (Seq.init a_limit Fun.id) (Seq.init b_limit Fun.id)
  |> Seq.flat_map (fun (a, b) ->
      if a = b then Seq.return (a, b) else List.to_seq [ (a, b); (b, a) ])
  |> Seq.filter (fun (a, b) ->
      a > 0 && i + a < n && j + b + a < m && i + a - b >= 0 && i - b >= 0)
  |> List.of_seq |> List.sort_uniq compare |> List.to_seq

let size_limit arr i j =
  min (String.length arr.(i) - 1 - j) (Array.length arr - 1 - i)

let check arr i j =
  let curr = arr.(i).[j] in
  if curr <> '#' then 0
  else
    Seq.init (size_limit arr i j) (fun x -> x + 1)
    |> Seq.filter (fun size -> is_square arr i j size)
    |> Seq.length

let check2 arr i j =
  let curr = arr.(i).[j] in
  if curr <> '#' then 0
  else
    pair_seq arr i j
    |> Seq.filter (fun (a, b) -> is_square_rotated arr i j a b)
    |> Seq.length

let collect lines check_f =
  let arr = Array.of_list lines in
  let total = ref 0 in
  for i = 0 to Array.length arr - 1 do
    for j = 0 to String.length arr.(i) - 1 do
      total := !total + check_f arr i j
    done
  done;
  !total

let part1 lines = collect lines check
let part2 lines = collect lines check2

let solve file =
  let lines = In_channel.with_open_text file In_channel.input_lines in
  Printf.printf "%s\n  Part 1: %d\n  Part 2: %d\n" file (part1 lines)
    (part2 lines)

(* every argument is an input file, e.g. the example and the real input *)
let () = Sys.argv |> Array.to_list |> List.tl |> List.iter solve
