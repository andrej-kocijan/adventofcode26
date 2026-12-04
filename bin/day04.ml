let valid line pattern =
  Seq.init (Array.length line) Fun.id
  |> Seq.for_all (fun i ->
      let el = line.(i) and pix = i mod Array.length pattern in
      if el = '?' then true
      else if pattern.(pix) = '?' then (
        pattern.(pix) <- el;
        true)
      else el = pattern.(pix))

let rec instructions line size =
  let pattern = Array.sub line 0 size in
  if valid line pattern then size else instructions line (size + 1)

let part1 lines =
  lines
  |> List.map (fun line ->
      instructions (line |> String.to_seq |> Array.of_seq) 1)
  |> List.fold_left ( + ) 0

let part2 lines =
  let barcode = String.concat "" lines |> String.to_seq |> Array.of_seq in
  instructions barcode 1

let solve file =
  let lines = In_channel.with_open_text file In_channel.input_lines in
  Printf.printf "%s\n  Part 1: %d\n  Part 2: %d\n" file (part1 lines)
    (part2 lines)

(* every argument is an input file, e.g. the example and the real input *)
let () = Sys.argv |> Array.to_list |> List.tl |> List.iter solve
