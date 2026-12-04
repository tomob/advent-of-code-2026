open Aoc_2026

let all_colors = [ 'r'; 'o'; 'y'; 'g'; 'b'; 'v' ]

let reproduces instructions barcode =
  (not (Seq.is_empty instructions))
  && Seq.for_all2
       (fun c1 c2 -> if c2 = '?' then true else c1 = c2)
       (Seq.cycle instructions) barcode

let new_instructions instructions next =
  String.of_seq instructions ^ String.make 1 next |> String.to_seq

let rec shortest_instructions ?(instructions = Seq.empty) barcode colors_left =
  if reproduces instructions barcode then String.of_seq instructions
  else
    match colors_left with
    | [] -> ""
    | '?' :: rest ->
        List.map
          (fun next ->
            shortest_instructions
              ~instructions:(new_instructions instructions next)
              barcode rest)
          all_colors
        |> List.filter (fun i -> not (String.is_empty i))
        |> List.sort (fun ins1 ins2 ->
            Int.compare (String.length ins1) (String.length ins2))
        |> fun list -> List.nth_opt list 0 |> Option.value ~default:""
    | next :: rest ->
        shortest_instructions
          ~instructions:(new_instructions instructions next)
          barcode rest

let day04 path =
  let codes = Common.read_lines path (fun x -> String.to_seq x) in
  let sum =
    List.fold_left
      (fun sum barcode ->
        (* let start = Unix.gettimeofday () in *)
        let inst = shortest_instructions barcode (List.of_seq barcode) in
        (* let stop = Unix.gettimeofday () in *)
        (* Printf.printf "Instructions length for %s: %s %d (took %fms)\n" *)
        (*   (String.of_seq barcode) inst (String.length inst) *)
        (*   (1000. *. (stop -. start)); *)
        sum + String.length inst)
      0 codes
  in
  Printf.printf "Sum of instructions: %d\n" sum

let () = Common.runner day04
