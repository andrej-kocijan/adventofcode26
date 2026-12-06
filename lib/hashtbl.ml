include Stdlib.Hashtbl

let find_or_default tbl key default = Option.value (find_opt tbl key) ~default

let incr tbl key =
  match Stdlib.Hashtbl.find_opt tbl key with
  | Some x -> Stdlib.Hashtbl.replace tbl key (x + 1)
  | None -> Stdlib.Hashtbl.replace tbl key 1

let decr tbl key =
  match Stdlib.Hashtbl.find_opt tbl key with
  | Some x -> Stdlib.Hashtbl.replace tbl key (x - 1)
  | None -> failwith "key not found"

let print tbl =
  tbl |> Stdlib.Hashtbl.to_seq |> List.of_seq |> List.sort compare
  |> List.iter (fun (k, v) -> Printf.printf "tbl %d -> %d\n" k v)
