open Aoc_2026

type op = Greater | Lesser

let string_of_op = function Greater -> ">" | Lesser -> "<"

type instruction =
  | Plus of int
  | Minus of int
  | PlusIf of op * int * int
  | MinusIf of op * int * int

let string_of_instruction = function
  | Plus v -> Printf.sprintf "acc = acc + %d" v
  | Minus v -> Printf.sprintf "acc = %d - acc " v
  | PlusIf (op, t, v) ->
      Printf.sprintf "acc = acc + %d if %s %d" v (string_of_op op) t
  | MinusIf (op, t, v) ->
      Printf.sprintf "acc = %d - acc if acc %s %d" v (string_of_op op) t

let plus_re = Str.regexp {|acc = acc \+ \([-0-9]+\)|}

let plusif_re =
  Str.regexp {|acc = acc \+ \([-0-9]+\) if acc \(<\|>\) \([-0-9]+\)|}

let minus_re = Str.regexp {|acc = \([-0-9]+\) - acc|}

let minusif_re =
  Str.regexp {|acc = \([-0-9]+\) - acc if acc \(<\|>\) \([-0-9]+\)|}

let instruction_of_string line =
  if Str.string_match plusif_re line 0 then
    PlusIf
      ( (if Str.matched_group 2 line = ">" then Greater else Lesser),
        Str.matched_group 3 line |> int_of_string,
        Str.matched_group 1 line |> int_of_string )
  else if Str.string_match minusif_re line 0 then
    MinusIf
      ( (if Str.matched_group 2 line = ">" then Greater else Lesser),
        Str.matched_group 3 line |> int_of_string,
        Str.matched_group 1 line |> int_of_string )
  else if Str.string_match plus_re line 0 then
    Plus (Str.matched_group 1 line |> int_of_string)
  else if Str.string_match minus_re line 0 then
    Minus (Str.matched_group 1 line |> int_of_string)
  else failwith ("Invalid input line " ^ line)

let run_instruction acc ins =
  match ins with
  | Plus v -> acc + v
  | Minus v -> v - acc
  | PlusIf (Greater, t, v) when acc > t -> acc + v
  | PlusIf (Lesser, t, v) when acc < t -> acc + v
  | MinusIf (Greater, t, v) when acc > t -> v - acc
  | MinusIf (Lesser, t, v) when acc < t -> v - acc
  | _ -> acc

let run program start_acc =
  List.fold_left (fun acc -> run_instruction acc) start_acc program

let day11 path =
  let instructions = Common.read_lines path instruction_of_string in
  let id = run instructions 2026 in
  Printf.printf "Shelf id: %d\n" id;
  ()

let () = Common.runner day11
