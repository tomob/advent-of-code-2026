open Aoc_2026

let find_iter_and_pos n =
  let iter = ref 0 in
  let pos = ref n in
  while !pos >= 0 do
    incr iter;
    pos := !pos - !iter
  done;
  !iter - 1 + abs !pos - 1

let rec find_pos ?(iter = 0) pos =
  if pos < 0 then iter + abs pos - 2
  else find_pos ~iter:(iter + 1) (pos - (iter + 1))

let rec find_absolute_pos n len =
  if n < len then n else find_absolute_pos (find_pos (n - len)) len

let print_numbers pass =
  let len = String.length pass in
  let pos = ref len in
  let s = ref pass in
  Seq.iter
    (fun pos ->
      s :=
        !s
        ^ (String.sub !s pos (pos + 1)
          |> String.to_seq |> List.of_seq |> List.rev |> List.to_seq
          |> String.of_seq);

      Printf.printf "%s\n" !s)
    (Seq.take 11 (Seq.ints 0));
  String.iteri (fun i c -> Printf.printf "%2d %c\n" i c) pass;
  for iter = 0 to 10 do
    for i = 0 to iter do
      let calc_pos = find_pos (!pos - len) in
      Printf.printf
        "%2d %c iter: %2d iter bracket: %2d-%2d pos %2d calc_pos: %2d (ð%2d) \
         absolute: %2d\n"
        !pos (String.get !s !pos) iter iter (2 * iter)
        ((2 * iter) - i)
        calc_pos
        ((2 * iter) - i - calc_pos)
        (find_absolute_pos !pos len);
      incr pos
    done
  done

let get_password pass_seed start len =
  let pass_len = String.length pass_seed in
  Seq.ints 0
  |> Seq.drop (start - 1)
  |> Seq.take len
  |> Seq.map (fun pos -> String.get pass_seed (find_absolute_pos pos pass_len))
  |> String.of_seq

let day08 path =
  let raw = Common.read_lines path (fun l -> l) in
  let seed =
    List.nth raw 0 |> String.split_on_char ':' |> fun l ->
    List.nth l 1 |> String.trim
  in
  let start =
    List.nth raw 1 |> String.split_on_char ':' |> fun l ->
    List.nth l 1 |> String.trim |> int_of_string
  in
  let length =
    List.nth raw 2 |> String.split_on_char ':' |> fun l ->
    List.nth l 1 |> String.trim |> int_of_string
  in
  let pass = get_password seed start length in
  Printf.printf "Password is: %s\n" pass

let () = Common.runner day08
