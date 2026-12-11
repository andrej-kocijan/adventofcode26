include Stdlib.String

let rev s =
  let n = length s in
  init n (fun i -> get s (n - 1 - i))

let contains s needle =
  let n = length s and m = length needle in
  let rec go i = i + m <= n && (sub s i m = needle || go (i + 1)) in
  go 0
