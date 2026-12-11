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

module Range = struct
  type t = int * int

  let compare = Stdlib.compare
  let create lo hi = (lo, hi)
  let below t (lo, hi) = t < lo
  let above t (lo, hi) = t > hi
  let mem t (lo, hi) = t >= lo && t <= hi
  let lo = fst
  let hi = snd
  let invalid = (0, -1)

  (**)
  let move v (lo, hi) = (lo - v, hi - v)
  let move_flip v (lo, hi) = (v - hi, v - lo)
  let size (lo, hi) = hi - lo + 1
  let to_string (lo, hi) = Printf.sprintf "[%d..%d]" lo hi
end

module RangeSet = struct
  module RS = Set.Make (Range)

  type t = RS.t

  let normalize_list rangelist =
    rangelist
    |> List.filter (fun (lo, hi) -> lo <= hi)
    |> List.sort compare
    |> List.fold_left
         (fun acc (lo, hi) ->
           (* merge overlapping or touching ranges *)
           match acc with
           | (l, h) :: rest when lo <= h + 1 -> (l, max h hi) :: rest
           | _ -> (lo, hi) :: acc)
         []
    |> RS.of_list

  let normalize rangeset = rangeset |> RS.to_list |> normalize_list
  let create () = RS.empty
  let map = RS.map
  let to_list = RS.to_list
  let of_list = normalize_list
  let singleton = RS.singleton
  let count range = RS.fold (fun range acc -> acc + Range.size range) range 0

  let to_string rs =
    Printf.sprintf "%s"
      (RS.to_list rs |> List.map Range.to_string
      |> List.fold_left (fun acc s -> acc ^ " " ^ s) "")
end

let rec rev_run program rangeset =
  match program with
  | [] -> rangeset
  | ins :: rest -> begin
      match ins with
      | Plus v ->
          RangeSet.map (fun r -> Range.move v r) rangeset
          |> RangeSet.normalize |> rev_run rest
      | Minus v ->
          RangeSet.map (fun r -> Range.move_flip v r) rangeset
          |> RangeSet.normalize |> rev_run rest
      | PlusIf (Greater, t, v) ->
          RangeSet.to_list rangeset
          |> List.concat_map (fun range ->
              let a = Range.move v range in
              let b = range in
              [
                (match a with
                | r when Range.mem t r -> (t + 1, Range.hi r)
                | r when Range.below t r -> r
                | _ -> Range.invalid);
                (match b with
                | r when Range.mem t r -> (Range.lo r, t)
                | r when Range.below t r -> Range.invalid
                | r -> r);
              ])
          |> RangeSet.of_list |> rev_run rest
      | PlusIf (Lesser, t, v) ->
          RangeSet.to_list rangeset
          |> List.concat_map (fun range ->
              let a = Range.move v range in
              let b = range in
              [
                (match a with
                | r when Range.mem t r -> (Range.lo r, t - 1)
                | r when Range.above t r -> r
                | r -> Range.invalid);
                (match b with
                | r when Range.mem t r -> (t, Range.hi r)
                | r when Range.above t r -> Range.invalid
                | r -> r);
              ])
          |> RangeSet.of_list |> rev_run rest
      | MinusIf (Greater, t, v) ->
          RangeSet.to_list rangeset
          |> List.concat_map (fun range ->
              let a = Range.move_flip v range in
              let b = range in
              [
                (match a with
                | r when Range.mem t r -> (t + 1, Range.hi r)
                | r when Range.below t r -> r
                | r -> Range.invalid);
                (match b with
                | r when Range.mem t r -> (Range.lo r, t)
                | r when Range.below t r -> Range.invalid
                | r -> r);
              ])
          |> RangeSet.of_list |> rev_run rest
      | MinusIf (Lesser, t, v) ->
          RangeSet.to_list rangeset
          |> List.concat_map (fun range ->
              let a = Range.move_flip v range in
              let b = range in
              [
                (match a with
                | r when Range.mem t r -> (Range.lo r, t - 1)
                | r when Range.above t r -> r
                | r -> Range.invalid);
                (match b with
                | r when Range.mem t r -> (t, Range.hi r)
                | r when Range.above t r -> Range.invalid
                | r -> r);
              ])
          |> RangeSet.of_list |> rev_run rest
    end

let run program start_acc =
  List.fold_left (fun acc -> run_instruction acc) start_acc program

let day11 path =
  let instructions = Common.read_lines path instruction_of_string in
  let id = run instructions 2026 in
  Printf.printf "Shelf id: %d\n" id;

  (* part 2 *)
  let ids =
    rev_run (List.rev instructions)
      (RangeSet.singleton (Range.create 2026 2026))
  in
  Printf.printf "Number of location ids: %d" (RangeSet.count ids);
  print_endline "";
  ()

let () = Common.runner day11
