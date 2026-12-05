open Aoc_2026

type op =
  | Append of int32
  | Multiply of int32
  | Divide of int32
  | Replace of int32 * int32
  | Oct
  | Bksp

let op_to_str = function
  | Append n -> Printf.sprintf "[%ld]" n
  | Multiply n -> Printf.sprintf "[*%ld]" n
  | Divide n -> Printf.sprintf "[/%ld]" n
  | Replace (a, b) -> Printf.sprintf "[%ld->%ld]" a b
  | Oct -> "[oct]"
  | Bksp -> "[bksp]"

let append_parser = Str.regexp {|\[\([0-9]\)\]|}
let multiply_parser = Str.regexp {|\[\*\([0-9]\)\]|}
let divide_parser = Str.regexp {|\[/\([0-9]\)\]|}
let replace_parser = Str.regexp {|\[\([0-9]\)->\([0-9]\)\]|}

let parse = function
  | "[oct]" -> Oct
  | "[bksp]" -> Bksp
  | s when Str.string_match append_parser s 0 ->
      Append (Str.matched_group 1 s |> Int32.of_string)
  | s when Str.string_match multiply_parser s 0 ->
      Multiply (Str.matched_group 1 s |> Int32.of_string)
  | s when Str.string_match divide_parser s 0 ->
      Divide (Str.matched_group 1 s |> Int32.of_string)
  | s when Str.string_match replace_parser s 0 ->
      Replace
        ( Str.matched_group 1 s |> Int32.of_string,
          Str.matched_group 2 s |> Int32.of_string )
  | _ -> raise (Invalid_argument "blah")

let sequences_up_to n xs =
  let rec build len =
    if len = 0 then [ [] ]
    else
      List.concat_map
        (fun prefix -> List.map (fun x -> prefix @ [ x ]) xs)
        (build (len - 1))
  in
  List.concat_map build (List.init n (fun i -> i + 1))

let append display n =
  if Int32.of_string display = 0l then Int32.to_string n
  else display ^ Int32.to_string n

let multiply display n =
  Int32.mul (Int32.of_string display) n |> Int32.to_string

let divide display n = Int32.div (Int32.of_string display) n |> Int32.to_string

let replace display a b =
  let from = String.get (Int32.to_string a) 0 in
  let to_ = String.get (Int32.to_string b) 0 in
  String.map (fun c -> if c = from then to_ else c) display

let oct display = Int32.of_string display |> Printf.sprintf "%lo"

let backspace display =
  if String.length display = 1 then "0"
  else String.sub display 0 (String.length display - 1)

let rec execute display program =
  match program with
  | [] -> Int32.of_string display
  | Append n :: rest -> execute (append display n) rest
  | Multiply n :: rest -> execute (multiply display n) rest
  | Divide n :: rest -> execute (divide display n) rest
  | Replace (a, b) :: rest -> execute (replace display a b) rest
  | Oct :: rest -> execute (oct display) rest
  | Bksp :: rest -> execute (backspace display) rest

let day05 file =
  let instruction_set =
    Common.read_full file |> Str.split (Str.regexp " ") |> List.map parse
  in
  let programs = sequences_up_to 3 instruction_set in
  let sum =
    List.map (fun p -> execute "0" p) programs
    |> List.sort_uniq Int32.compare
    |> List.fold_left Int32.add 0l
  in
  Printf.printf "Sum of all numbers: %ld\n" sum

let () = Common.runner day05
