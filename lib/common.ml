let read_lines path convert =
  let ic = open_in path in
  Fun.protect
    ~finally:(fun () -> close_in ic)
    (fun () ->
      let rec loop acc =
        match input_line ic with
        | line -> loop (convert line :: acc)
        | exception End_of_file -> List.rev acc
      in
      loop [])

let read_full path =
  In_channel.with_open_bin path In_channel.input_all |> String.trim

let read_char_grid path =
  read_lines path String.to_seq |> List.map Array.of_seq |> Array.of_list

let print_char_grid grid =
  Array.iter (fun row -> print_endline (String.of_seq (Array.to_seq row))) grid

let runner fn =
  if Array.length Sys.argv < 2 then
    raise (Invalid_argument "Usage: day02 <input file>")
  else fn Sys.argv.(1)
