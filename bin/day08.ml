open Aoc_2026

let rec find_pos ?(iter = 0) pos =
  if pos < 0 then iter + abs pos - 2
  else find_pos ~iter:(iter + 1) (pos - (iter + 1))

let rec find_absolute_pos n len =
  if n < len then n else find_absolute_pos (find_pos (n - len)) len

let get_password pass_seed start len =
  let pass_len = String.length pass_seed in
  Seq.ints (start - 1)
  |> Seq.take len
  |> Seq.map (fun pos -> String.get pass_seed (find_absolute_pos pos pass_len))
  |> String.of_seq

let get_value_after_colon s =
  String.split_on_char ':' s |> fun l -> List.nth l 1 |> String.trim

let day08 path =
  let raw = Common.read_lines path (fun l -> l) in
  let seed = List.nth raw 0 |> get_value_after_colon in
  let start = List.nth raw 1 |> get_value_after_colon |> int_of_string in
  let length = List.nth raw 2 |> get_value_after_colon |> int_of_string in

  let pass1 = get_password seed start length in
  Printf.printf "Password (part 1) is: %s\n" pass1;
  let pass2 = get_password seed (start + 100_000_000_000_000) length in
  Printf.printf "Password (part 2) is: %s\n" pass2

let () = Common.runner day08
