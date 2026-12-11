open Adventofcode26

let big_N = 14142136
let size seed_s n = seed_s + (n * (n + 1) / 2)

let find_n seed need =
  let seed_s = String.length seed in
  let rec fnr n = if size seed_s n >= need then n else fnr (n + 1) in
  fnr 0

let extend seed need =
  let rec extend_r current n =
    if String.length current >= need then current
    else
      let appendix = String.sub current (n - 1) n |> String.rev in
      extend_r (current ^ appendix) (n + 1)
  in
  extend_r seed 1

let parse lines =
  Scanf.sscanf (String.concat "\n" lines)
    "Seed: %s Password start: %d Password length: %d" (fun seed start len ->
      (seed, start, len))

let part1 lines =
  let seed, start, len = parse lines in
  String.sub (extend seed (start + len - 1)) (start - 1) len

let part2 lines =
  let seed, start, len = parse lines in
  let big_start = start + 100000000000000 in
  let n = find_n seed (big_start + len - 1) in
  let big_seed = extend seed (2 * n) in
  String.sub (String.sub big_seed n n |> String.rev) 0 len

let solve file =
  let lines = In_channel.with_open_text file In_channel.input_lines in
  Printf.printf "%s\n  Part 1: %s\n  Part 2: %s\n" file (part1 lines)
    (part2 lines)

(* every argument is an input file, e.g. the example and the real input *)
let () = Sys.argv |> Array.to_list |> List.tl |> List.iter solve
