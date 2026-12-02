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
