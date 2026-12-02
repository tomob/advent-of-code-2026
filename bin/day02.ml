open Aoc_2026

let waypoint_section = String.to_seq "roygbv"
let waypoints = Seq.cycle waypoint_section |> Seq.drop 1
(* Starting at first position *)

let test_program1 = "obbvb"
let test_program2 = "roygbv"
let test_program3 = "vbgyor"
let test_program4 = "vvvvvv"

let rec distance ?(acc=0) program waypoints =
  match program with
  | [] -> acc
  | next::rest ->
    let prefix = Seq.take_while (fun c -> c != next) waypoints in
    let prefix_length = 1 + Seq.length prefix in
    distance ~acc:(acc + prefix_length) rest (Seq.drop prefix_length waypoints)

let () =
  if Array.length Sys.argv < 2 then
    raise (Invalid_argument "Usage: day02 <input file>")
  else
    let input =
      Common.read_full Sys.argv.(1)
      |> String.to_seq
      |> List.of_seq
    in
    Printf.printf "Distance: %d\n" (distance input waypoints)
